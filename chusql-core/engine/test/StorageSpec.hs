module StorageSpec (spec) where

import ChuSQL.Core.Engine (runStatementM)
import ChuSQL.Core.Engine.Error (errorCode)
import ChuSQL.Core.Engine.Parallel (poolRun, workerPool)
import ChuSQL.Core.Engine.Storage (IndexResult (..), MonadStorage (..))
import ChuSQL.Core.Engine.Storage.FFI (closeStorage, maintainStorage, openStorage)
import ChuSQL.Core.Engine.Storage.IPC (IPCStorage (..), StorageLink (..), closeConnection, defaultEnv, doListTables, envForDatabase, localStorageLink, runIPCStorage, sendRawRequest, setStorageLink)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Control.Concurrent (forkFinally, forkIO, killThread)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (bracket_, finally)
import Control.Monad ((>=>), replicateM_, void, when)
import Data.Either (isLeft, isRight)
import Data.List (intercalate, isInfixOf, sortOn)
import GHC.IO.Encoding (getForeignEncoding, latin1, setForeignEncoding)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, renameFile)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec
import TestDatabase
import TestSession
import qualified ChuSQL.Core.Engine.Runtime.Query as Bound
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC

-- 存储请求、连接生命周期与真实动态库。

-- | 运行存储请求、连接生命周期与真实动态库测试
spec :: Spec
spec = do
    describe "Storage read failures" $ do
        it "rejects storage that silently ignores a bound read guard" $ do
            setStorageLink
                StorageLink
                    { slRequest = \_ -> pure (Right (BSC.pack "{\"status\":\"rows\",\"rows\":[]}"))
                    , slClose = pure ()
                    }
            ( runIPCStorage (withSchemaGuard [] (scan "ignored"))
                    `shouldReturn` Left "storage did not confirm bound schema guard"
                )
                `finally` closeConnection
        it "rejects an ignored write handshake before sending the mutation" $ do
            requests <- newMVar []
            setStorageLink
                StorageLink
                    { slRequest = \payload -> do
                        modifyMVar_ requests (pure . (payload :))
                        pure (Right (BSC.pack "{\"status\":\"ok\"}"))
                    , slClose = pure ()
                    }
            flip finally closeConnection $ do
                runIPCStorage
                    ( withWriteSchemaGuard
                        [("ignored", users)]
                        (insert "ignored" [("id", VInt 1)])
                    )
                    `shouldReturn` Left "storage did not confirm bound schema guard"
                sent <- readMVar requests
                length sent `shouldBe` 1
                sent `shouldSatisfy` all (BS.isInfixOf (BSC.pack "\"method\":\"validate_write\""))
        it "propagates catalog failures through snapshot, schema and SQL" $ do
            setStorageLink
                StorageLink
                    { slRequest = \_ -> pure (Right (BSC.pack "{\"status\":\"error\",\"message\":\"catalog unavailable\"}"))
                    , slClose = pure ()
                    }
            flip finally closeConnection $ do
                fmap (fmap (map fst)) (runIPCStorage snapshot) `shouldReturn` Left "catalog unavailable"
                fmap (fmap (map fst)) (runIPCStorage schema) `shouldReturn` Left "catalog unavailable"
                runIPCStorage (runStatementM (CreateTable "blocked" [("id", TInt)]))
                    `shouldReturn` Left "catalog unavailable"

        it "rejects the entire snapshot when a table scan fails" $ do
            setStorageLink
                StorageLink
                    { slRequest = \payload ->
                        pure $
                            Right $
                                BSC.pack $
                                    if BSC.pack "list_catalog" `BS.isInfixOf` payload
                                        then "{\"status\":\"catalog\",\"schemas\":[{\"table\":\"broken\",\"columns\":[],\"row_count\":1}]}"
                                        else "{\"status\":\"error\",\"message\":\"data page unreadable\"}"
                    , slClose = pure ()
                    }
            (fmap (fmap (map fst)) (runIPCStorage snapshot) `shouldReturn` Left "data page unreadable") `finally` closeConnection

    describe "Storage lifecycle and cancellation" $ do
        it "waits for concurrent requests before closing the storage link" $ do
            started <- newChan
            release <- newEmptyMVar
            finished <- newChan
            closing <- newEmptyMVar
            closed <- newEmptyMVar
            setStorageLink
                StorageLink
                    { slRequest = \_ -> writeChan started () >> readMVar release >> pure (Right BS.empty)
                    , slClose = putMVar closed ()
                    }
            flip finally (void (tryPutMVar release ()) >> closeConnection) $ do
                replicateM_ 2 (void (forkIO (sendRawRequest BS.empty >>= writeChan finished)))
                timeout 1000000 (replicateM_ 2 (readChan started)) `shouldReturn` Just ()
                void (forkIO (putMVar closing () >> closeConnection))
                takeMVar closing
                timeout 100000 (readMVar closed) `shouldReturn` Nothing
                putMVar release ()
                replicateM_ 2 (timeout 1000000 (readChan finished) `shouldReturn` Just (Right BS.empty))
                timeout 1000000 (readMVar closed) `shouldReturn` Just ()
                sendRawRequest BS.empty `shouldReturn` Left "storage not configured"
                closeConnection

        it "keeps the pool usable after cancellation while all workers are busy" $ do
            pool <- workerPool 4
            started <- newChan
            release <- newEmptyMVar
            finished <- newEmptyMVar
            void (forkIO (poolRun pool (replicate 4 (writeChan started () >> readMVar release)) >> putMVar finished ()))
            flip finally (void (tryPutMVar release ())) $ do
                timeout 1000000 (replicateM_ 4 (readChan started)) `shouldReturn` Just ()
                replicateM_ 2 (timeout 100000 (poolRun pool (replicate 3 (pure ()))) `shouldReturn` Nothing)
                putMVar release ()
                timeout 1000000 (takeMVar finished) `shouldReturn` Just ()
                timeout 1000000 (poolRun pool [pure ()]) `shouldReturn` Just [()]

        it "releases the storage link when an in-flight request is cancelled" $ do
            started <- newEmptyMVar
            release <- newEmptyMVar
            finished <- newEmptyMVar
            closed <- newEmptyMVar
            setStorageLink
                StorageLink
                    { slRequest = \_ -> putMVar started () >> takeMVar release >> pure (Right BS.empty)
                    , slClose = putMVar closed ()
                    }
            thread <- forkFinally (sendRawRequest BS.empty) (const (putMVar finished ()))
            flip finally (killThread thread >> closeConnection) $ do
                timeout 1000000 (takeMVar started) `shouldReturn` Just ()
                killThread thread
                timeout 1000000 (takeMVar finished) `shouldReturn` Just ()
                timeout 1000000 closeConnection `shouldReturn` Just ()
                readMVar closed `shouldReturn` ()

    describe "ChuSQL.Core.Engine.Storage.IPC" $ do
        it "uses UTF-8 config paths regardless of the foreign string encoding" $ do
            tmp <- getTemporaryDirectory
            stamp <- uniqueStamp
            let dir = tmp </> ("chusql-utf8-" ++ stamp)
                config = dir </> "settings-é.toml"
            createDirectoryIfMissing True dir
            flip finally (cleanSessionDir dir) $ do
                original <- writeSessionConfig dir
                renameFile original config
                encoding <- getForeignEncoding
                bracket_ (setForeignEncoding latin1) (setForeignEncoding encoding) $ do
                    opened <- openStorage (Just config)
                    case opened of
                        Left err -> expectationFailure err
                        Right handle -> closeStorage handle
                    maintainStorage config (BSC.pack "{\"mode\":\"unknown\"}") `shouldReturn` Left "invalid maintenance mode"

        it "preserves each worker's storage open error" $ do
            tmp <- getTemporaryDirectory
            stamp <- uniqueStamp
            pool <- workerPool 4
            let paths = [tmp </> ("missing-ffi-" ++ stamp ++ "-" ++ show n) | n <- [1 .. 16 :: Int]]
                -- \| 检查打开失败并归还意外成功的句柄
                checkOpen path = do
                    opened <- openStorage (Just path)
                    case opened of
                        Left err -> do
                            err `shouldContain` "config file not found"
                            err `shouldContain` path
                        Right handle -> closeStorage handle >> expectationFailure "expected missing config error"
            void (poolRun pool (map checkOpen paths))

        it "returns FFI input errors from workers and remains usable" $ do
            withTestSession $ \srv -> do
                pool <- workerPool 4
                -- \| 检查无效 UTF-8 的请求与维护错误
                let checkErrors = do
                        requested <- sendRawRequest (BS.pack [255])
                        requested `shouldSatisfy` either (isInfixOf "request is not valid UTF-8") (const False)
                        maintained <- maintainStorage (dataDir srv ++ ".toml") (BS.pack [255])
                        maintained `shouldSatisfy` either (isInfixOf "invalid utf-8") (const False)
                void (poolRun pool (replicate 16 checkErrors))
                sendRawRequest (BSC.pack "{\"method\":\"ping\"}")
                    `shouldReturn` Right (BSC.pack "{\"status\":\"pong\"}")

        it "executes bound writes and CHECKs through real storage" $ withTestDatabase $ do
            checkedSql "CREATE DOMAIN quantity AS INT" `shouldReturn` Right []
            checkedSql "CREATE TABLE bound_writes (qty quantity DEFAULT 2, id INT, name TEXT CHECK (length(name) > 1))"
                `shouldReturn` Right []
            checkedSql "INSERT INTO bound_writes (id, name) VALUES (1, 'abc'), (2, 'def')" `shouldReturn` Right []
            rejectedInsert <- checkedSql "INSERT INTO bound_writes (id, qty, qty, name) VALUES (99, 1, 9, 'ok')"
            rejectedInsert `shouldSatisfy` either (isInfixOf "INSERT: duplicate target column: qty") (const False)
            checkedSql "SELECT id, qty FROM bound_writes"
                `shouldReturn` Right
                    [[("id", VInt 1), ("qty", VInt 2)], [("id", VInt 2), ("qty", VInt 2)]]
            checkedSql "UPDATE bound_writes SET qty = qty + (SELECT MIN(id) FROM bound_writes) WHERE id = 1"
                `shouldReturn` Right []
            checkedSql "UPDATE bound_writes SET qty = qty + 1, qty = qty + id WHERE id = 1"
                `shouldReturn` Right []
            rejected <- checkedSql "UPDATE bound_writes SET qty = qty + 10, name = 'x' WHERE id = 1"
            rejected `shouldSatisfy` either (isInfixOf "CHECK on name failed") (const False)
            checkedSql "DELETE FROM bound_writes WHERE qty = 2" `shouldReturn` Right []
            checkedSql "SELECT id, qty, name FROM bound_writes"
                `shouldReturn` Right
                    [[("id", VInt 1), ("qty", VInt 5), ("name", VStr "abc")]]

        it "updates overflow rows and reopens full UTF-8 index keys" $ withTestSession $ \srv -> do
            let prefix = replicate 341 '界'
                body = replicate 4000 '长'
            withServerEnv srv $ do
                mapM_ (\sql -> ipcSql sql `shouldReturn` Right [])
                    [ "CREATE TABLE notes (id INT, code STR, body STR)"
                    , "CREATE INDEX ON notes (code)"
                    , "INSERT INTO notes (id, code, body) VALUES (1, '" ++ prefix ++ "a', 'old'), (2, '" ++ prefix ++ "b', 'other')"
                    , "UPDATE notes SET body = '" ++ body ++ "' WHERE id = 1"
                    ]
                ipcSql ("UPDATE notes SET code = '" ++ prefix ++ "ab' WHERE id = 1") >>= (`shouldSatisfy` isLeft)
            closeConnection
            openSessionIn (dataDir srv)
            withServerEnv srv $ do
                ipcSql ("SELECT body FROM notes WHERE code = '" ++ prefix ++ "a'") `shouldReturn` Right [[("body", VStr body)]]
                ipcSql "DELETE FROM notes WHERE id = 1" `shouldReturn` Right []
                ipcSql "SELECT id FROM notes" `shouldReturn` Right [[("id", VInt 2)]]

        it "keeps DECIMAL integer inputs and decimal ties through FFI and restart" $ do
            withTestSession $ \srv -> do
                withServerEnv srv $
                    mapM_
                        (\source -> ipcSql source `shouldReturn` Right [])
                        [ "CREATE DOMAIN money AS DECIMAL(21,2)"
                        , "CREATE TABLE decimal_inputs (id INT, whole money, rounded DECIMAL(4,2))"
                        , "INSERT INTO decimal_inputs (id, whole, rounded) VALUES (1, 9007199254740993, 0.545), (2, -9007199254740993, -0.555)"
                        , "CREATE INDEX ON decimal_inputs (whole)"
                        , "UPDATE decimal_inputs SET whole = whole + 1 WHERE id = 1"
                        , "CREATE TABLE decimal_wide (amount DECIMAL(23,2))"
                        , "INSERT INTO decimal_wide (amount) VALUES (1.23e19)"
                        , "CREATE TABLE ledger (id INT, amount DECIMAL(32,3) UNIQUE)"
                        , "INSERT INTO ledger (id, amount) VALUES (1, 9007199254740993.125), (2, 9007199254740993.126), (3, 123456789012345678901234.567)"
                        , "CREATE INDEX ON ledger (amount)"
                        , "CREATE TABLE cents (amount DECIMAL(6,2))"
                        , "INSERT INTO cents (amount) VALUES " ++ intercalate "," (replicate 100 "(0.01)")
                        ]
                closeConnection
                openSessionIn (dataDir srv)
                withServerEnv srv $ do
                    ipcSql "SELECT whole, rounded FROM decimal_inputs ORDER BY id"
                        `shouldReturn` Right
                            [[("whole", VDecimal 9007199254740994), ("rounded", VDecimal 0.54)], [("whole", VDecimal (-9007199254740993)), ("rounded", VDecimal (-0.56))]]
                    ipcSql "SELECT id FROM decimal_inputs WHERE whole = 9007199254740994"
                        `shouldReturn` Right [[("id", VInt 1)]]
                    ipcSql "SELECT amount FROM ledger WHERE amount > 9007199254740993 ORDER BY id"
                        `shouldReturn` Right [[("amount", VDecimal n)] | n <- [9007199254740993.125, 9007199254740993.126, 123456789012345678901234.567]]
                    ipcSql "INSERT INTO ledger (id, amount) VALUES (4, 9007199254740993.1251)" >>= (`shouldSatisfy` isLeft)
                    ipcSql "SELECT SUM(amount) AS total, AVG(amount) AS mean FROM cents"
                        `shouldReturn` Right [[("total", VDecimal 1), ("mean", VDecimal 0.01)]]
                    ipcSql "SELECT amount FROM decimal_wide"
                        `shouldReturn` Right [[("amount", VDecimal 1.23e19)]]

        it "checks foreign keys before WAL and reopens cascaded tables" $ withTestSession $ \srv -> do
            withServerEnv srv $ do
                mapM_ (\sql -> ipcSql sql `shouldReturn` Right [])
                    [ "CREATE TABLE p (id INT PRIMARY KEY)"
                    , "CREATE TABLE c (id INT PRIMARY KEY, pid INT, FOREIGN KEY (pid) REFERENCES p(id) ON DELETE CASCADE)"
                    , "CREATE TABLE leaf (id INT PRIMARY KEY, cid INT REFERENCES c(id) ON DELETE RESTRICT)"
                    , "INSERT INTO p (id) VALUES (1), (2)"
                    , "INSERT INTO c (id, pid) VALUES (10, 1), (20, 2), (30, NULL)"
                    , "INSERT INTO leaf (id, cid) VALUES (100, 10)"
                    ]
                mapM_ (ipcSql >=> (`shouldSatisfy` isLeft))
                    [ "DROP TABLE p", "UPDATE p SET id = 3 WHERE id = 1", "DELETE FROM p WHERE id = 1"
                    , "INSERT INTO c (id, pid) VALUES (40, 2), (50, 999)", "UPDATE c SET pid = 9 WHERE id = 30"
                    ]
                ipcSql "SELECT id FROM c ORDER BY id" `shouldReturn` Right [[("id", VInt n)] | n <- [10,20,30]]
                ipcSql "DELETE FROM leaf WHERE id = 100" `shouldReturn` Right []
                ipcSql "DELETE FROM p WHERE id = 1" `shouldReturn` Right []
            closeConnection
            openSessionIn (dataDir srv)
            withServerEnv srv $ do
                ipcSql "SELECT id FROM p" `shouldReturn` Right [[("id", VInt 2)]]
                ipcSql "SELECT id FROM c ORDER BY id" `shouldReturn` Right [[("id", VInt n)] | n <- [20,30]]
                ipcSql "INSERT INTO c (id, pid) VALUES (99, 1)" >>= (`shouldSatisfy` isLeft)

        it "keeps enclosing scopes distinct through real storage" $ withTestDatabase $ do
            checkedSql "CREATE TABLE scope_far (id INT)" `shouldReturn` Right []
            checkedSql "CREATE TABLE scope_near (id INT)" `shouldReturn` Right []
            checkedSql "INSERT INTO scope_far (id) VALUES (1), (2)" `shouldReturn` Right []
            checkedSql "INSERT INTO scope_near (id) VALUES (10), (11)" `shouldReturn` Right []
            checkedSql "SELECT o.id, (SELECT (SELECT id) FROM scope_near n WHERE n.id = o.id + 9) AS nearest FROM scope_far o"
                `shouldReturn` Right
                    [ [("o.id", VInt 1), ("nearest", VInt 10)]
                    , [("o.id", VInt 2), ("nearest", VInt 11)]
                    ]

        it "keeps composite comparisons, hashes and join fallback consistent after restart" $ do
            withTestSession $ \srv -> do
                withServerEnv srv $
                    mapM_
                        (\source -> ipcSql source `shouldReturn` Right [])
                        [ "CREATE DOMAIN int_list AS [Int]"
                        , "CREATE TABLE composite_keys (id int_list, xs [Double])"
                        , "INSERT INTO composite_keys (id, xs) VALUES (LIST<Int>(10), LIST<Double>(-0.0)), (LIST<Int>(2), LIST<Double>(0.0)), (LIST<Int>(2), LIST<Double>(0.0))"
                        ]
                closeConnection
                openSessionIn (dataDir srv)
                withServerEnv srv $ do
                    ipcSql "SELECT COUNT(*) AS n FROM composite_keys a INNER JOIN composite_keys b ON a.id = b.id"
                        `shouldReturn` Right [[("n", VInt 5)]]
                    ipcSql "SELECT COUNT(*) AS n FROM composite_keys WHERE id = LIST<Int>(2)"
                        `shouldReturn` Right [[("n", VInt 2)]]
                    ipcSql "SELECT COUNT(*) AS n FROM composite_keys GROUP BY id ORDER BY id"
                        `shouldReturn` Right [[("n", VInt 2)], [("n", VInt 1)]]
                    ipcSql "SELECT COUNT(*) AS n FROM (SELECT DISTINCT xs FROM composite_keys) d"
                        `shouldReturn` Right [[("n", VInt 1)]]
                    ipcSql "UPDATE composite_keys SET xs = LIST<Double>(2.5) WHERE id = LIST<Int>(10)"
                        `shouldReturn` Right []
                    ipcSql "DELETE FROM composite_keys WHERE id = LIST<Int>(2)" `shouldReturn` Right []
                    ipcSql "SELECT COUNT(*) AS n FROM composite_keys" `shouldReturn` Right [[("n", VInt 1)]]
                    ipcSql "CREATE INDEX ON composite_keys (id)" >>= (`shouldSatisfy` isLeft)

        it "persists runtime type identities and nested values across restart" $ do
            withTestSession $ \srv -> do
                originalRows <- withServerEnv srv $ do
                    checkedSql "CREATE TABLE compound (id Int, xs [Int], opt Maybe String, pair (Int, String), text String)" `shouldReturn` Right []
                    checkedSql "INSERT INTO compound (id, xs, opt, pair, text) VALUES (1, LIST<Int>(1, 2), MAYBE<String>('x'), TUPLE<Int, String>(3, 'y'), 'abc')" `shouldReturn` Right []
                    checkedSql "SELECT xs, opt, pair, length(text) FROM compound"
                originalRows `shouldSatisfy` isRight
                closeConnection
                openSessionIn (dataDir srv)
                reloadedRows <- withServerEnv srv $ checkedSql "SELECT xs, opt, pair, length(text) FROM compound"
                reloadedRows `shouldBe` originalRows
                withServerEnv srv $ do
                    checkedSql "INSERT INTO compound (xs) VALUES (LIST<String>('wrong'))" >>= (`shouldSatisfy` isLeft)
                    checkedSql "UPDATE compound SET xs = LIST<Int>(9) WHERE id = 1" `shouldReturn` Right []
                    updated <- checkedSql "SELECT xs FROM compound WHERE id = 1"
                    updated `shouldSatisfy` isRight

        it "projects scan columns and preserves constant rows" $ withTestDatabase $ do
            runIPCStorage (insertMany "projected" [[("id", VInt 1), ("name", VStr "one")], [("id", VInt 2), ("name", VNull)]]) `shouldReturn` Right ()
            runIPCStorage (scanColumns "projected" ["name"]) `shouldReturn` Right [[("name", VStr "one")], [("name", VNull)]]
            runIPCStorage (scanColumns "projected" []) `shouldReturn` Right [[], []]
            result <- checkedSql "SELECT 1 FROM projected"
            fmap (map (map snd)) result `shouldBe` Right [[VInt 1], [VInt 1]]
            checkedSql "SELECT p.name FROM projected p ORDER BY p.id DESC" `shouldReturn` Right [[("p.name", VNull)], [("p.name", VStr "one")]]

        it "recreates a dropped column without resurrecting old values" $ withTestDatabase $ do
            mapM_
                (\sql -> checkedSql sql `shouldReturn` Right [])
                [ "CREATE TABLE reused (id int, secret str)"
                , "INSERT INTO reused (id, secret) VALUES (1, 'old')"
                , "ALTER TABLE reused DROP COLUMN secret"
                , "ALTER TABLE reused ADD COLUMN secret str DEFAULT 'new'"
                ]
            checkedSql "SELECT secret FROM reused" `shouldReturn` Right [[("secret", VStr "new")]]
            checkedSql "SELECT secret FROM reused WHERE id = 1" `shouldReturn` Right [[("secret", VStr "new")]]

        it "scans typed and batch rows in order and reports missing tables" $ withTestDatabase $ do
            let row = [("id", VInt 7), ("name", VStr "Alice"), ("flag", VBool True)]
            runIPCStorage (insert "users" row) `shouldReturn` Right ()
            rows <- runIPCStorage (scan "users")
            (map sortRow <$> rows) `shouldBe` Right [sortRow row]
            result <- runIPCStorage (scan "no_such_table")
            result `shouldSatisfy` isLeft
            runIPCStorage (insertMany "many" [[("id", VInt i)] | i <- [1 .. 20 :: Int]]) `shouldReturn` Right ()
            batch <- runIPCStorage (scan "many")
            fmap (map (lookup "id")) batch `shouldBe` Right (map (Just . VInt) [1 .. 20])

        it "looks up a string index" $ withTestDatabase $ do
            runIPCStorage (insert "names" [("id", VInt 1), ("name", VStr "alice")]) `shouldReturn` Right ()
            runIPCStorage (insert "names" [("id", VInt 2), ("name", VStr "bob")]) `shouldReturn` Right ()
            runIPCStorage (createIndex "names" "name") `shouldReturn` Right ()
            found <- runIPCStorage (lookupByColumn "names" "name" (VStr "bob"))
            fmap (lookup "id") (indexRow found) `shouldBe` Just (Just (VInt 2))
            missing <- runIPCStorage (lookupByColumn "names" "name" (VStr "dave"))
            missing `shouldBe` Right (IndexRows [])

        it "range scans an indexed column" $ withTestDatabase $ do
            runIPCStorage (insert "rng" [("id", VInt 1), ("code", VInt 100)]) `shouldReturn` Right ()
            runIPCStorage (insert "rng" [("id", VInt 2), ("code", VInt 200)]) `shouldReturn` Right ()
            runIPCStorage (insert "rng" [("id", VInt 3), ("code", VInt 300)]) `shouldReturn` Right ()
            runIPCStorage (createIndex "rng" "code") `shouldReturn` Right ()
            hit <- runIPCStorage (scanRange "rng" "code" (Just (VInt 200, True)) (Just (VInt 300, True)))
            fmap (fmap (map (lookup "id"))) hit `shouldBe` Right (Just [Just (VInt 2), Just (VInt 3)])
            open <- runIPCStorage (scanRange "rng" "code" (Just (VInt 200, False)) (Just (VInt 300, True)))
            fmap (fmap (map (lookup "id"))) open `shouldBe` Right (Just [Just (VInt 3)])
            runIPCStorage (scanRange "rng" "nope" Nothing Nothing) `shouldReturn` Right Nothing

        it "looks up inserted ids and replaces rows with rebuilt indexes" $ withTestDatabase $ do
            let original = [("id", VInt 1), ("name", VStr "Alice")]
                replacement = [("id", VInt 9), ("name", VStr "Zoe")]
            runIPCStorage (insert "rb" original) `shouldReturn` Right ()
            found <- runIPCStorage (lookupByColumn "rb" "id" (VInt 1))
            fmap sortRow (indexRow found) `shouldBe` Just (sortRow original)
            runIPCStorage (lookupByColumn "rb" "id" (VInt 8)) `shouldReturn` Right (IndexRows [])
            runIPCStorage (replaceAll "rb" [replacement, [("id", VInt 8)]]) `shouldReturn` Right ()
            rows <- runIPCStorage (scan "rb")
            fmap (map sortRow) rows `shouldBe` Right [sortRow replacement, [("id", VInt 8)]]
            old <- runIPCStorage (lookupByColumn "rb" "id" (VInt 1))
            old `shouldBe` Right (IndexRows [])
            new <- runIPCStorage (lookupByColumn "rb" "id" (VInt 9))
            fmap sortRow (indexRow new) `shouldBe` Just (sortRow replacement)

        it "lists the same tables through the catalog and the full snapshot" $ withTestDatabase $ do
            runIPCStorage (insert "a" [("id", VInt 1)]) `shouldReturn` Right ()
            runIPCStorage (insert "b" [("id", VInt 2)]) `shouldReturn` Right ()
            env <- defaultEnv
            doListTables env `shouldReturn` Right ["a", "b"]
            Right db <- runIPCStorage snapshot
            map fst db `shouldBe` ["a", "b"]
            map (length . tableRows . snd) db `shouldBe` [1, 1]
            map (map (lookup "id") . tableRows . snd) db `shouldBe` [[Just (VInt 1)], [Just (VInt 2)]]
        it "rejects a bound query after a same-schema persistent table recreation" $ withTestDatabase $ do
            runIPCStorage (createTable "rebuilt" [("id", TInt)]) `shouldReturn` Right ()
            Right catalog <- runIPCStorage schema
            let bound = parseStatement "SELECT id FROM rebuilt" >>= Bound.bindQuery catalog
            case bound of
                Left err -> expectationFailure err
                Right query -> do
                    runIPCStorage (Bound.executeQueryM query) `shouldReturn` Right []
                    runIPCStorage (dropTable "rebuilt") `shouldReturn` Right ()
                    runIPCStorage (createTable "rebuilt" [("id", TInt)]) `shouldReturn` Right ()
                    changed <- runIPCStorage (Bound.executeQueryM query)
                    changed `shouldSatisfy` either (isInfixOf "bound query object changed") (const False)
        it "preserves persistent versions in snapshots and rejects restored schema" $ withTestDatabase $ do
            runIPCStorage (createTable "versioned" [("id", TInt)]) `shouldReturn` Right ()
            Right catalog <- runIPCStorage schema
            Right contents <- runIPCStorage snapshot
            fmap tableSchemaVersion (lookup "versioned" catalog) `shouldBe` Just (Just 1)
            fmap tableSchemaVersion (lookup "versioned" contents) `shouldBe` Just (Just 1)
            case parseStatement "SELECT id FROM versioned" >>= Bound.bindQuery catalog of
                Left err -> expectationFailure err
                Right query -> do
                    runIPCStorage (replaceSchema "versioned" [("id", TInt), ("extra", TStr)] []) `shouldReturn` Right ()
                    runIPCStorage (replaceSchema "versioned" [("id", TInt)] []) `shouldReturn` Right ()
                    changed <- runIPCStorage (Bound.executeQueryM query)
                    changed `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)
        it "rejects a DDL race between schema validation and the actual read" $ do
            withTestSession $ \srv -> withServerEnv srv $ do
                runIPCStorage (createTable "raced" [("id", TInt)]) `shouldReturn` Right ()
                Right catalog <- runIPCStorage schema
                closeConnection
                Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                setStorageLink
                    link
                        { slRequest = \payload -> do
                            when (BSC.pack "schema_guard" `BS.isInfixOf` payload) $
                                do
                                    changed <-
                                        slRequest
                                            link
                                            ( BSC.pack
                                                "{\"method\":\"replace_schema\",\"database\":\"ipctest\",\"table\":\"raced\",\"columns\":[{\"name\":\"id\",\"ty\":\"int\"},{\"name\":\"extra\",\"ty\":\"str\"}],\"rows\":[]}"
                                            )
                                    changed
                                        `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                            slRequest link payload
                        }
                case parseStatement "SELECT id FROM raced" >>= Bound.bindQuery catalog of
                    Left err -> expectationFailure err
                    Right query -> do
                        result <- runIPCStorage (Bound.executeQueryM query)
                        result `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)

        it "rejects restored-schema races at the actual INSERT UPDATE DELETE and ALTER write" $ do
            mapM_
                ( \(method, sql) -> withTestSession $ \srv -> withServerEnv srv $ do
                    runIPCStorage (createTable "write_race" [("id", (plainColumn CInt){columnUnique = True}), ("qty", TInt)]) `shouldReturn` Right ()
                    runIPCStorage (insert "write_race" [("id", VInt 1), ("qty", VInt 5)]) `shouldReturn` Right ()
                    closeConnection
                    Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                    setStorageLink
                        link
                            { slRequest = \payload -> do
                                when
                                    ( BSC.pack "schema_guard" `BS.isInfixOf` payload
                                        && BSC.pack ("\"method\":\"" ++ method ++ "\"") `BS.isInfixOf` payload
                                    )
                                    $ do
                                        added <- slRequest link (BSC.pack "{\"method\":\"replace_schema\",\"database\":\"ipctest\",\"table\":\"write_race\",\"columns\":[{\"name\":\"id\",\"ty\":\"int\",\"unique\":true},{\"name\":\"qty\",\"ty\":\"int\"},{\"name\":\"extra\",\"ty\":\"str\"}],\"rows\":[{\"id\":1,\"qty\":5,\"extra\":\"x\"}]}")
                                        added `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                                        restored <- slRequest link (BSC.pack "{\"method\":\"replace_schema\",\"database\":\"ipctest\",\"table\":\"write_race\",\"columns\":[{\"name\":\"id\",\"ty\":\"int\",\"unique\":true},{\"name\":\"qty\",\"ty\":\"int\"}],\"rows\":[{\"id\":1,\"qty\":5}]}")
                                        restored `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                                slRequest link payload
                            }
                    case parseStatement sql of
                        Left err -> expectationFailure err
                        Right statement -> do
                            result <- runIPCStorage (runStatementM statement)
                            result `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)
                            runIPCStorage (scan "write_race") `shouldReturn` Right [[("id", VInt 1), ("qty", VInt 5)]]
                )
                [ ("insert_batch", "INSERT INTO write_race (id, qty) VALUES (2, 9)")
                , ("replace_all", "UPDATE write_race SET qty = qty + 1")
                , ("delete_keys", "DELETE FROM write_race WHERE id = 1")
                , ("replace_schema", "ALTER TABLE write_race ADD COLUMN note TEXT")
                ]

        it "rechecks cross-database subquery dependencies before publishing a write" $ do
            withTestSession $ \srv -> withServerEnv srv $ do
                runIPCStorage (createTable "write_target" [("id", TInt)]) `shouldReturn` Right ()
                runIPCStorage (insert "write_target" [("id", VInt 1)]) `shouldReturn` Right ()
                runIPCStorage (createDatabase "write_source") `shouldReturn` Right ()
                runIPCStorage (createTable "write_source.source" [("id", TInt)]) `shouldReturn` Right ()
                runIPCStorage (insert "write_source.source" [("id", VInt 2)]) `shouldReturn` Right ()
                closeConnection
                Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                setStorageLink
                    link
                        { slRequest = \payload -> do
                            when
                                ( BSC.pack "schema_guard" `BS.isInfixOf` payload
                                    && BSC.pack "\"method\":\"replace_all\"" `BS.isInfixOf` payload
                                )
                                $ do
                                    changed <- slRequest link (BSC.pack "{\"method\":\"replace_schema\",\"database\":\"write_source\",\"table\":\"source\",\"columns\":[{\"name\":\"id\",\"ty\":\"bigint\"}],\"rows\":[{\"id\":2}]}")
                                    changed `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                            slRequest link payload
                        }
                case parseStatement "UPDATE ipctest.write_target SET id = (SELECT id FROM write_source.source)" of
                    Left err -> expectationFailure err
                    Right statement -> do
                        result <- runIPCStorageIn (runStatementM statement) (envForDatabase Nothing)
                        result `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)
                        runIPCStorage (scan "write_target") `shouldReturn` Right [[("id", VInt 1)]]

        it "guards newly referenced DOMAIN definitions during ALTER" $ do
            withTestSession $ \srv -> withServerEnv srv $ do
                runIPCStorage (runStatementM (CreateDomain "new_quantity" (DomainDefinition (plainColumn CInt) []))) `shouldReturn` Right []
                runIPCStorage (createTable "domain_target" [("id", TInt)]) `shouldReturn` Right ()
                closeConnection
                Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                setStorageLink
                    link
                        { slRequest = \payload -> do
                            when
                                ( BSC.pack "schema_guard" `BS.isInfixOf` payload
                                    && BSC.pack "\"method\":\"replace_schema\"" `BS.isInfixOf` payload
                                )
                                $ do
                                    changed <- slRequest link (BSC.pack "{\"method\":\"replace_schema\",\"database\":\"ipctest\",\"table\":\"__system_domain_new_quantity\",\"columns\":[{\"name\":\"base\",\"ty\":\"bigint\"}],\"rows\":[]}")
                                    changed `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                            slRequest link payload
                        }
                case parseStatement "ALTER TABLE domain_target ADD COLUMN qty new_quantity" of
                    Left err -> expectationFailure err
                    Right statement -> do
                        result <- runIPCStorage (runStatementM statement)
                        result `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)
                        Right catalog <- runIPCStorage schema
                        fmap (map fst . tableCols) (lookup "domain_target" catalog) `shouldBe` Just ["id"]

        it "two sessions keep their own database" $ do
            withTestSession $ \_ -> do
                let alpha = envForDatabase (Just "alpha")
                    beta = envForDatabase (Just "beta")
                runIPCStorageIn (createDatabase "alpha") alpha `shouldReturn` Right ()
                runIPCStorageIn (createDatabase "beta") beta `shouldReturn` Right ()
                runIPCStorageIn (insert "iso" [("id", VInt 1)]) alpha `shouldReturn` Right ()
                runIPCStorageIn (insert "iso" [("id", VInt 2)]) beta `shouldReturn` Right ()
                runIPCStorageIn (scan "iso") alpha `shouldReturn` Right [[("id", VInt 1)]]
                runIPCStorageIn (scan "iso") beta `shouldReturn` Right [[("id", VInt 2)]]

        it "persists altered domain defaults and inherited checks through actual FFI" $ do
            withTestSession $ \srv -> do
                withServerEnv srv $ do
                    mapM_
                        (\sql -> ipcSql sql `shouldReturn` Right [])
                        [ "CREATE DOMAIN quantity AS INT DEFAULT 2 CHECK (VaLuE > 0)"
                        , "CREATE DOMAIN child AS quantity NOT NULL"
                        , "CREATE TABLE items (id INT, qty child)"
                        , "INSERT INTO items (id) VALUES (1)"
                        , "ALTER DOMAIN quantity SET DEFAULT 3"
                        , "ALTER DOMAIN QUANTITY ADD CONSTRAINT BOUNDED CHECK (VALUE < 10)"
                        ]
                    ipcSql "ALTER DOMAIN quantity ADD CHECK (VALUE > 5)" >>= (`shouldSatisfy` isLeft)
                closeConnection
                openSessionIn (dataDir srv)
                withServerEnv srv $ do
                    ipcSql "INSERT INTO items (id) VALUES (2)" `shouldReturn` Right []
                    ipcSql "SELECT qty FROM items ORDER BY id"
                        `shouldReturn` Right [[("qty", VInt 2)], [("qty", VInt 3)]]
                    mapM_
                        (ipcSql >=> (`shouldSatisfy` isLeft))
                        [ "UPDATE items SET qty = 10"
                        , "INSERT INTO items (qty) VALUES (NULL)"
                        , "ALTER DOMAIN quantity SET DEFAULT 0"
                        ]
                    ipcSql "ALTER DOMAIN QUANTITY DROP CONSTRAINT BOUNDED" `shouldReturn` Right []
                    ipcSql "UPDATE items SET qty = 10" `shouldReturn` Right []
        it "rejects domain alteration when a writer changes the validated snapshot" $ do
            withTestSession $ \srv -> withServerEnv srv $ do
                mapM_
                    (\sql -> ipcSql sql `shouldReturn` Right [])
                    [ "CREATE DOMAIN quantity AS INT"
                    , "CREATE TABLE items (qty quantity)"
                    , "INSERT INTO items (qty) VALUES (4)"
                    ]
                closeConnection
                Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                setStorageLink
                    link
                        { slRequest = \payload -> do
                            when (BSC.pack "\"method\":\"alter_domain\"" `BS.isInfixOf` payload) $ do
                                written <- slRequest link (BSC.pack "{\"method\":\"insert\",\"database\":\"ipctest\",\"table\":\"items\",\"row\":{\"qty\":0}}")
                                written `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                            slRequest link payload
                        }
                result <- ipcSql "ALTER DOMAIN quantity ADD CHECK (VALUE > 0)"
                fmap errorCode (either Right (const (Left "expected conflict")) result) `shouldBe` Right "serialization_failure"
                ipcSql "SELECT qty FROM items"
                    `shouldReturn` Right [[("qty", VInt 4)], [("qty", VInt 0)]]
                ipcSql "INSERT INTO items (qty) VALUES (-1)" `shouldReturn` Right []
        it "guards domain constraints while creating a dependent table" $ do
            withTestSession $ \srv -> withServerEnv srv $ do
                ipcSql "CREATE DOMAIN quantity AS INT" `shouldReturn` Right []
                closeConnection
                Right link <- localStorageLink (Just (dataDir srv ++ ".toml"))
                setStorageLink
                    link
                        { slRequest = \payload -> do
                            when
                                ( BSC.pack "schema_guard" `BS.isInfixOf` payload
                                    && BSC.pack "\"method\":\"create_table\"" `BS.isInfixOf` payload
                                )
                                $ do
                                    changed <- slRequest link (BSC.pack "{\"method\":\"replace_schema\",\"database\":\"ipctest\",\"table\":\"__system_domain_quantity\",\"columns\":[{\"name\":\"base\",\"ty\":\"int\",\"nullable\":false}],\"rows\":[]}")
                                    changed `shouldSatisfy` either (const False) (BS.isInfixOf (BSC.pack "ok"))
                            slRequest link payload
                        }
                result <- ipcSql "CREATE TABLE items (qty quantity DEFAULT NULL)"
                result `shouldSatisfy` either (isInfixOf "bound query schema changed") (const False)
                runIPCStorage (scan "items") >>= (`shouldSatisfy` isLeft)

        it "persists enum labels defaults and indexes across actual FFI restart" $ do
            let labels = ["READER", "作者", "q'uote", "a,b)", "domain(unrelated,str)"]
            withTestSession $ \srv -> do
                withServerEnv srv $ do
                    mapM_
                        (\sql -> ipcSql sql `shouldReturn` Right [])
                        [ "CREATE TYPE role AS ENUM ('READER', '作者', 'q''uote', 'a,b)', 'domain(unrelated,str)')"
                        , "CREATE TABLE enum_members (id INT, role role DEFAULT 'READER' UNIQUE)"
                        , "INSERT INTO enum_members (id) VALUES (1)"
                        , "INSERT INTO enum_members (id, role) VALUES (2, '作者'), (3, 'q''uote'), (4, 'a,b)')"
                        , "CREATE INDEX ON enum_members (role)"
                        , "CREATE DOMAIN unrelated AS TEXT"
                        , "DROP DOMAIN unrelated"
                        ]
                closeConnection
                openSessionIn (dataDir srv)
                withServerEnv srv $ do
                    ipcSql "SELECT role FROM enum_members WHERE role = '作者'" `shouldReturn` Right [[("role", VEnum "role" labels "作者")]]
                    ipcSql "SELECT role FROM enum_members ORDER BY id" `shouldReturn` Right [[("role", VEnum "role" labels value)] | value <- ["READER", "作者", "q'uote", "a,b)"]]
                    ipcSql "UPDATE enum_members SET role = 'reader' WHERE id = 1" >>= (`shouldSatisfy` isLeft)
                    ipcSql "INSERT INTO enum_members (id, role) VALUES (5, '作者')" >>= (`shouldSatisfy` isLeft)
                    ipcSql "DROP TYPE role" >>= (`shouldSatisfy` isLeft)
                    ipcSql "DELETE FROM enum_members WHERE id = 1" `shouldReturn` Right []
                    ipcSql "INSERT INTO enum_members (id) VALUES (5)" `shouldReturn` Right []
                    ipcSql "SELECT role FROM enum_members WHERE id = 5" `shouldReturn` Right [[("role", VEnum "role" labels "READER")]]

        it "persists nested domains and named columns across restart" $ do
            withTestSession $ \srv -> do
                withServerEnv srv $ do
                    runIPCStorage (runStatementM (CreateDomain "label" (DomainDefinition (plainColumn (CVarchar 3)) []))) `shouldReturn` Right []
                    runIPCStorage (runStatementM (CreateDomain "product_label" (DomainDefinition (plainColumn (CDomain "label" CStr)) []))) `shouldReturn` Right []
                    runIPCStorage (runStatementM (CreateTable "typed" [("name", plainColumn (CDomain "product_label" CStr))])) `shouldReturn` Right []
                    runIPCStorage (runStatementM (Insert "typed" ["name"] [[LitStr "abc"]])) `shouldReturn` Right []
                closeConnection
                openSessionIn (dataDir srv)
                withServerEnv srv $ do
                    runIPCStorage (runStatementM ShowDomains) `shouldReturn` Right [[("domain", VStr "label"), ("base_type", VStr "varchar(3)")], [("domain", VStr "product_label"), ("base_type", VStr "domain(label,varchar(3))")]]
                    runIPCStorage (runStatementM (Insert "typed" ["name"] [[LitStr "long"]])) >>= (`shouldSatisfy` isLeft)
                    runIPCStorage (runStatementM (DropDomain "label")) >>= (`shouldSatisfy` isLeft)

        it "rows survive a restart on the same data directory" $ do
            withTestSession $ \srv -> do
                withServerEnv srv $ runIPCStorage (insert "persist" [("id", VInt 42)]) `shouldReturn` Right ()
                closeConnection
                openSessionIn (dataDir srv)
                rows <- withServerEnv srv $ runIPCStorage (scan "persist")
                (map sortRow <$> rows) `shouldBe` Right [sortRow [("id", VInt 42)]]

        it "an unusable config path yields Left without throwing" $ do
            opened <- localStorageLink (Just "no/such/dir/chusql-core-storage.toml")
            case opened of
                Left err -> err `shouldSatisfy` (not . null)
                Right _ -> expectationFailure "opening a missing config file should fail"

        it "without a link the storage layer reports Left instead of throwing" $ do
            closeConnection
            result <- runIPCStorage (scan "users")
            result `shouldSatisfy` isLeft
        it "INSERT then SELECT WHERE id = k" $ withTestDatabase $ do
            _ <-
                runIPCStorage
                    ( runStatementM
                        (CreateTable "ipc_idx" [("id", TInt), ("name", TStr)])
                    )
            _ <-
                runIPCStorage
                    ( runStatementM
                        (Insert "ipc_idx" ["id", "name"] [[LitInt 42, LitStr "Zoe"]])
                    )
            result <-
                runIPCStorage
                    ( runStatementM
                        ( Select
                            { selectItems = [("name", Col "name")]
                            , selectFrom = FromTable Nothing "ipc_idx"
                            , selectWhere = Just (Eq (Col "id") (LitInt 42))
                            , selectGroupBy = []
                            , selectHaving = Nothing
                            , selectOrderBy = []
                            , selectLimit = Nothing
                            }
                        )
                    )
            result `shouldBe` Right [[("name", VStr "Zoe")]]
        -- 存储层的日志现在直接打在本进程的输出里，没有单独的 debug.log 可读；
        -- 「走索引而不是全表扫」由下面 CREATE INDEX 那组用例与 Rust 侧 runtime 测试覆盖。

        it "keeps correlated outer references out of physical scan columns" $ withTestDatabase $ do
            runIPCStorage (runStatementM (CreateTable "outer_t" [("id", TInt), ("name", TStr)])) `shouldReturn` Right []
            runIPCStorage (runStatementM (CreateTable "inner_t" [("id", TInt), ("user_id", TInt), ("unused", TStr)])) `shouldReturn` Right []
            runIPCStorage (runStatementM (Insert "outer_t" ["id", "name"] [[LitInt 1, LitStr "one"], [LitInt 2, LitStr "two"]])) `shouldReturn` Right []
            runIPCStorage (runStatementM (Insert "inner_t" ["id", "user_id", "unused"] [[LitInt 10, LitInt 1, LitStr "x"]])) `shouldReturn` Right []
            case parseStatement "SELECT u.name FROM outer_t u WHERE EXISTS (SELECT id FROM inner_t o WHERE o.user_id = u.id)" of
                Left err -> expectationFailure err
                Right statement -> runIPCStorage (runStatementM statement) `shouldReturn` Right [[("u.name", VStr "one")]]

        it "CREATE INDEX makes a query on that column use the index" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "ix_t" [("id", TInt), ("code", TInt)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        (Insert "ix_t" ["id", "code"] [[LitInt 1, LitInt 500], [LitInt 2, LitInt 501]])
                    )

            withoutIndex <- runIPCStorage (lookupByColumn "ix_t" "code" (VInt 501))
            withoutIndex `shouldBe` Right NoIndex
            scanned <- runIPCStorage (runStatementM (makeSelect ["code"] "ix_t" (Just (Eq (Col "code") (LitInt 501)))))
            scanned `shouldBe` Right [[("code", VInt 501)]]

            created <- runIPCStorage (runStatementM (CreateIndex "ix_t" "code"))
            created `shouldBe` Right []
            withIndex <- runIPCStorage (lookupByColumn "ix_t" "code" (VInt 501))
            fmap sortRow (indexRow withIndex)
                `shouldBe` Just (sortRow [("id", VInt 2), ("code", VInt 501)])
            indexed <- runIPCStorage (runStatementM (makeSelect ["code"] "ix_t" (Just (Eq (Col "code") (LitInt 501)))))
            indexed `shouldBe` Right [[("code", VInt 501)]]

            _ <- runIPCStorage (runStatementM (Insert "ix_t" ["id", "code"] [[LitInt 3, LitInt 502]]))
            fresh <- runIPCStorage (lookupByColumn "ix_t" "code" (VInt 502))
            fmap sortRow (indexRow fresh)
                `shouldBe` Just (sortRow [("id", VInt 3), ("code", VInt 502)])

        it "schema carries the row count, index list and column statistics" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "meta_t" [("id", TInt), ("code", TInt)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        (Insert "meta_t" ["id", "code"] [[LitInt 1, LitInt 500], [LitInt 2, LitInt 501]])
                    )
            _ <- runIPCStorage (runStatementM (CreateIndex "meta_t" "code"))
            Right db <- runIPCStorage schema
            case lookup "meta_t" db of
                Nothing -> expectationFailure "meta_t missing from schema"
                Just t -> do
                    fmap metaRowCount (tableMeta t) `shouldBe` Just 2
                    fmap metaIndexes (tableMeta t) `shouldBe` Just ["id", "code"]
                    fmap (sortOn fst . map (\(c, d, _) -> (c, d)) . metaDistinct) (tableMeta t)
                        `shouldBe` Just [("code", 2), ("id", 2)]

        it "CREATE INDEX accepts duplicates and returns every matching row" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "dup_ix" [("id", TInt), ("age", TInt)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        (Insert "dup_ix" ["id", "age"] [[LitInt 1, LitInt 30], [LitInt 2, LitInt 30]])
                    )
            res <- runIPCStorage (runStatementM (CreateIndex "dup_ix" "age"))
            res `shouldBe` Right []
            found <- runIPCStorage (lookupByColumn "dup_ix" "age" (VInt 30))
            case found of
                Right (IndexRows rows) -> map (lookup "id") rows `shouldBe` [Just (VInt 1), Just (VInt 2)]
                _ -> expectationFailure "expected an indexed lookup with rows"

        it "DELETE removes only the matching rows" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "del_t" [("id", TInt), ("name", TStr)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        ( Insert
                            "del_t"
                            ["id", "name"]
                            [[LitInt 1, LitStr "A"], [LitInt 2, LitStr "B"], [LitInt 3, LitStr "C"]]
                        )
                    )
            _ <- runIPCStorage (runStatementM (Delete "del_t" (Just (Eq (Col "id") (LitInt 2)))))
            rows <- runIPCStorage (runStatementM (makeSelect ["name"] "del_t" Nothing))
            rows `shouldBe` Right [[("name", VStr "A")], [("name", VStr "C")]]
            gone <- runIPCStorage (lookupByColumn "del_t" "id" (VInt 2))
            gone `shouldBe` Right (IndexRows [])

        it "multi-row INSERT goes in one statement" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "many_t" [("id", TInt)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        (Insert "many_t" ["id"] [[LitInt i] | i <- [1 .. 50]])
                    )
            rows <- runIPCStorage (runStatementM (makeSelect ["id"] "many_t" Nothing))
            fmap length rows `shouldBe` Right 50

-- | 按列名把一行排序
sortRow :: Row -> Row
sortRow = sortOn fst

-- | 取出索引点查返回的那一行，取不到给 Nothing
indexRow :: Either String IndexResult -> Maybe Row
indexRow (Right (IndexRows (r : _))) = Just r
indexRow _ = Nothing

-- | 解析失败时直接报告测试用例错误
checkedSql :: String -> IO (Either String [Row])
checkedSql sql = case parseStatement sql of
    Left err -> expectationFailure err >> pure (Left err)
    Right statement -> runIPCStorage (runStatementM statement)

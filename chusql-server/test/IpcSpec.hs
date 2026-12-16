{-# LANGUAGE OverloadedStrings #-}

module IpcSpec (ipcConcurrencySpec) where

import ChuSQL.Core.Engine.Storage.IPC (Request (..), TableInfo (..), closeConnection, localStorageLink, setStorageLink)
import ChuSQL.Core.Model (Table (..), Value (..))
import ChuSQL.Core.Protocol (SnapshotRange (..), SnapshotSlice (..), TxnOp (..))
import ChuSQL.Server.Accounts (Principal (..))
import ChuSQL.Server.Backend (Backend (..), ipcBackend)
import ChuSQL.Server.Privileges (PrivilegeCommand (..), authorizeConnect, newPrivileges, runPrivilegeCommand)
import ChuSQL.Server.Session (QueryResult (..), authenticateSessionCoded, newSession, newSessionWith, runStatementCoded)
import Control.Concurrent (forkFinally, forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (UserInterrupt), evaluate, throwIO)
import Control.Monad (forM_, void, when)
import Data.Either (isLeft, lefts)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import ServerFixtures
import System.Mem.StableName (makeStableName)
import System.Timeout (timeout)
import Test.Hspec hiding (after, before)
import qualified ChuSQL.Server.Catalog as Catalog
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T

-- 通过真实存储检查服务端并发、事务及会话隔离。

-- | 记录快照及预览实际传回的各行列名
trackTransfers :: IORef [[[String]]] -> Backend -> Backend
trackTransfers transfers backend =
    backend
        { beReadTransaction = \budget token names slice -> do
            result <- beReadTransaction backend budget token names slice
            mapM_ record result
            pure result
        , bePreviewTransaction = \token names partial -> do
            result <- bePreviewTransaction backend token names partial
            mapM_ (record . snd) result
            pure result
        , beWithDatabase = trackTransfers transfers . beWithDatabase backend
        }
  where
    -- | 空行集也计一次请求
    record tables = modifyIORef' transfers (++ [[sort (map fst row) | (_, table) <- tables, row <- tableRows table]])

-- | 同一进程里开两个库：会话之间不串数据，也不互相挡路
ipcConcurrencySpec :: Spec
ipcConcurrencySpec = describe "server backend on the real storage" $ do
    it "walks a graph and stages writable WITH clauses as one atomic statement" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "cte"
        session <- newSession alpha "alpha" settings
        let run = mustSql session
            -- | 读取每次测试后的真实行集
            ids table = qrRows <$> run ("SELECT id FROM " <> table <> " ORDER BY id")
        _ <- run "USE alpha"
        _ <- run "CREATE TABLE edges (parent INT, child INT)"
        _ <- run "INSERT INTO edges (parent,child) VALUES (1,2),(1,3),(2,4),(3,4),(4,1)"
        _ <- run "CREATE TABLE nodes (id INT PRIMARY KEY)"
        _ <- run "CREATE TABLE archive (id INT PRIMARY KEY)"
        _ <- run "WITH RECURSIVE tree(n) AS (SELECT 1 UNION SELECT e.child FROM edges e JOIN tree t ON e.parent=t.n) INSERT INTO nodes (id) SELECT n FROM tree"
        ids "nodes" `shouldReturn` [[VInt n] | n <- [1..4]]
        let move = "WITH moved AS (DELETE FROM nodes WHERE id<=2 RETURNING *) INSERT INTO archive SELECT * FROM moved"
        _ <- run "BEGIN"
        _ <- run "SAVEPOINT s"
        _ <- run move
        ids "archive" `shouldReturn` [[VInt 1],[VInt 2]]
        _ <- run "ROLLBACK TO s"
        _ <- run "COMMIT"
        ids "archive" `shouldReturn` []
        _ <- run move
        ids "archive" `shouldReturn` [[VInt 1],[VInt 2]]
        let reject = runStatementCoded session
        isLeft <$> reject "WITH a AS (DELETE FROM nodes RETURNING id), b AS (INSERT INTO archive (id) VALUES (1) RETURNING id) SELECT id FROM a" `shouldReturn` True
        isLeft <$> reject "WITH a AS (DELETE FROM nodes RETURNING id) SELECT 1/(id-3) FROM a" `shouldReturn` True
        ids "nodes" `shouldReturn` [[VInt 3],[VInt 4]]
        let loop = "WITH RECURSIVE d AS (DELETE FROM nodes RETURNING id), r(n) AS (SELECT id FROM d UNION ALL SELECT n FROM r) SELECT * FROM r"
        failureCode <$> reject loop `shouldReturn` "recursion_limit"
        limited <- newSessionWith alpha "root" settings 2048 (const (pure ()))
        _ <- mustSql limited "USE alpha"
        failureCode <$> runStatementCoded limited loop `shouldReturn` "query_memory_limit"
        -- | 存储暂存成功后、提交之前模拟用户取消
        let interrupted backend = backend
                { beStageTransaction = \token ops deps -> do
                    beStageTransaction backend token ops deps `shouldReturn` Right ()
                    when (any deletesNodes ops) (throwIO UserInterrupt)
                    pure (Right ())
                , beWithDatabase = interrupted . beWithDatabase backend
                }
            -- | 只打断删除操作，允许恢复原来的写集
            deletesNodes (TxnReplace "nodes" []) = True
            deletesNodes _ = False
        cancelled <- newSession (interrupted alpha) "root" settings
        _ <- mustSql cancelled "USE alpha"
        let removeNodes = runStatementCoded cancelled "WITH d AS (DELETE FROM nodes RETURNING id) SELECT * FROM d"
        failureCode <$> removeNodes `shouldReturn` "query_cancelled"
        _ <- mustSql cancelled "BEGIN"
        _ <- mustSql cancelled "INSERT INTO archive (id) VALUES (5)"
        failureCode <$> removeNodes `shouldReturn` "query_cancelled"
        _ <- mustSql cancelled "COMMIT"
        ids "archive" `shouldReturn` [[VInt 1],[VInt 2],[VInt 5]]
        (qrRows <$> mustSql cancelled "SELECT id FROM nodes ORDER BY id") `shouldReturn` [[VInt 3],[VInt 4]]
        ids "nodes" `shouldReturn` [[VInt 3],[VInt 4]]
    forM_ [True, False] $ \insertFirst ->
        it ("rechecks foreign keys against the winning commit, insert first = " ++ show insertFirst) $ withIpcStorage $ do
            base <- ipcBackend
            mustRun (beStatement base "CREATE DATABASE alpha")
            let alpha = beWithDatabase base "alpha"
            settings <- tempSettingsPath "foreign-commit"
            writer <- newSession alpha "alpha" settings
            remover <- newSession alpha "alpha" settings
            forM_ [writer, remover] $ \session -> void (mustSql session "USE alpha")
            _ <- mustSql writer "CREATE TABLE customers (id INT PRIMARY KEY)"
            _ <- mustSql writer "CREATE TABLE purchases (id INT PRIMARY KEY, customer INT REFERENCES customers(id))"
            _ <- mustSql writer "INSERT INTO customers (id) VALUES (1)"
            forM_ [writer, remover] $ \session -> void (mustSql session "BEGIN")
            _ <- mustSql writer "INSERT INTO purchases (id, customer) VALUES (1, 1), (2, NULL)"
            _ <- mustSql remover "DELETE FROM customers WHERE id = 1"
            let (winner, loser) = if insertFirst then (writer, remover) else (remover, writer)
            _ <- mustSql winner "COMMIT"
            failureCode <$> runStatementCoded loser "COMMIT" `shouldReturn` "serialization_failure"
            _ <- mustSql loser "ROLLBACK"
            (qrRows <$> mustSql winner "SELECT id FROM customers") `shouldReturn` [[VInt 1] | insertFirst]
            (qrRows <$> mustSql winner "SELECT id FROM purchases ORDER BY id") `shouldReturn` (if insertFirst then [[VInt 1], [VInt 2]] else [])

    it "commits independent point reads but rejects a phantom in a previous empty range" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "narrow-reads"
        session <- newSession alpha "alpha" settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "CREATE TABLE items (id INT PRIMARY KEY)"
        _ <- mustSql session "CREATE TABLE actions (id INT PRIMARY KEY)"
        _ <- mustSql session "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE"
        _ <- mustSql session "SELECT id FROM items WHERE id = 1"
        mustRun (beStatement alpha "INSERT INTO items (id) VALUES (2)")
        _ <- mustSql session "INSERT INTO actions (id) VALUES (1)"
        _ <- mustSql session "COMMIT"
        _ <- mustSql session "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE"
        _ <- mustSql session "SELECT id FROM items WHERE id > 2 AND id <= 5"
        mustRun (beStatement alpha "INSERT INTO items (id) VALUES (5)")
        _ <- mustSql session "INSERT INTO actions (id) VALUES (2)"
        failureCode <$> runStatementCoded session "COMMIT" `shouldReturn` "serialization_failure"
        _ <- mustSql session "ROLLBACK"
        (qrRows <$> mustSql session "SELECT id FROM actions") `shouldReturn` [[VInt 1]]

    it "rejects write skew when two transactions read opposite keys" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "write-skew"
        first <- newSession alpha "alpha" settings
        second <- newSession alpha "alpha" settings
        forM_ [first, second] $ \session -> void (mustSql session "USE alpha")
        _ <- mustSql first "CREATE TABLE shifts (id INT PRIMARY KEY, active INT)"
        _ <- mustSql first "INSERT INTO shifts (id, active) VALUES (1, 1), (2, 1)"
        forM_ [first, second] $ \session -> void (mustSql session "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE")
        _ <- mustSql first "SELECT active FROM shifts WHERE id = 2"
        _ <- mustSql second "SELECT active FROM shifts WHERE id = 1"
        _ <- mustSql first "UPDATE shifts SET active = 0 WHERE id = 1"
        _ <- mustSql second "UPDATE shifts SET active = 0 WHERE id = 2"
        _ <- mustSql first "COMMIT"
        failureCode <$> runStatementCoded second "COMMIT" `shouldReturn` "serialization_failure"
        _ <- mustSql second "ROLLBACK"
        (qrRows <$> mustSql first "SELECT SUM(active) FROM shifts") `shouldReturn` [[VInt 1]]

    it "reads only matching foreign keys and merges partial inserts across savepoints" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "foreign-slice"
        transfers <- newIORef []
        session <- newSession (trackTransfers transfers alpha) "alpha" settings
        let run = void . mustSql session
        mapM_ run
            [ "USE alpha", "CREATE TABLE p (id INT PRIMARY KEY, note TEXT)"
            , "CREATE TABLE c (id INT PRIMARY KEY, pid INT REFERENCES p(id) ON DELETE CASCADE, note TEXT)"
            , "CREATE INDEX ON c (pid)"
            , "CREATE TABLE g (id INT PRIMARY KEY, cid INT REFERENCES c(id) ON DELETE CASCADE)"
            , "INSERT INTO p (id) VALUES (1),(2),(3)"
            , "INSERT INTO c (id,pid) VALUES (10,1),(11,1),(12,2)"
            , "INSERT INTO g (id,cid) VALUES (100,10),(101,11),(102,12)"
            ]
        writeIORef transfers []
        run "INSERT INTO c (id,pid) VALUES (13,3)"
        run "UPDATE c SET pid = 2 WHERE id = 13"
        readIORef transfers `shouldReturn`
            [ [], [["id"]], [["id","note","pid"]]
            , [["id","note","pid"]], [["id"],["id"]], [["id","note","pid"]]
            ]
        denied <- runStatementCoded session "UPDATE c SET pid = 99 WHERE id = 13"
        failureMessage denied `shouldSatisfy` T.isInfixOf "foreign key violation"
        run "BEGIN"
        run "SAVEPOINT original"
        run "INSERT INTO c (id,pid) VALUES (14,2)"
        (qrRows <$> mustSql session "SELECT pid FROM c WHERE id = 14") `shouldReturn` [[VInt 2]]
        run "ROLLBACK TO original"
        run "COMMIT"
        run "DELETE FROM p WHERE id = 1"
        (qrRows <$> mustSql session "SELECT id, pid FROM c ORDER BY id") `shouldReturn` [[VInt 12,VInt 2],[VInt 13,VInt 2]]
        (qrRows <$> mustSql session "SELECT id FROM g") `shouldReturn` [[VInt 102]]

    it "restores cascaded rows at a savepoint and publishes them together" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "savepoint-cascade"
        session <- newSession alpha "alpha" settings
        let run = void . mustSql session
        mapM_ run
            [ "USE alpha", "CREATE TABLE p (id INT PRIMARY KEY)"
            , "CREATE TABLE c (id INT PRIMARY KEY, pid INT REFERENCES p(id) ON DELETE CASCADE)"
            , "INSERT INTO p (id) VALUES (1)", "INSERT INTO c (id, pid) VALUES (10, 1)"
            , "BEGIN", "SAVEPOINT keep_rows", "DELETE FROM p WHERE id = 1"
            ]
        (qrRows <$> mustSql session "SELECT id FROM c") `shouldReturn` []
        run "ROLLBACK TO keep_rows"
        (qrRows <$> mustSql session "SELECT id FROM c") `shouldReturn` [[VInt 10]]
        run "DELETE FROM p WHERE id = 1"
        run "COMMIT"
        (qrRows <$> mustSql session "SELECT id FROM c") `shouldReturn` []

    it "creates only missing privilege tables using the current catalog" $ withIpcStorage $ do
        base <- ipcBackend
        attempts <- newIORef []
        let internal = beWithDatabase base "system"
            tracked = internal{beStatement = \sql -> modifyIORef' attempts (++ [sql]) >> beStatement internal sql}
        directory <- Catalog.newCatalog tracked
        Catalog.ensureCatalog directory `shouldReturn` Right ()
        writeIORef attempts []
        Catalog.ensureCatalog directory `shouldReturn` Right ()
        readIORef attempts `shouldReturn` []
        mustRun (beStatement internal "DROP TABLE __system_members")
        Catalog.ensureCatalog directory `shouldReturn` Right ()
        readIORef attempts `shouldReturn` ["CREATE TABLE __system_members (role VARCHAR(64), member VARCHAR(64))"]
        broken <- Catalog.newCatalog tracked{beCatalog = pure (Left "catalog unavailable")}
        writeIORef attempts []
        Catalog.ensureCatalog broken `shouldReturn` Left "catalog unavailable"
        readIORef attempts `shouldReturn` []
    it "reuses catalog object identities while checking ordinary connections" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE first (id INT)")
        mustRun (beStatement alpha "CREATE TABLE second (id INT)")
        fmap void (beAccounts base (ReqAccountCreate "alice" "hash")) `shouldReturn` Right ()
        lookups <- newIORef (0 :: Int)
        let tracked = base{beStorage = \payload -> do
                case payload of
                    A.Object fields | KM.lookup "method" fields == Just (A.String "resolve_object") && KM.member "table" fields -> modifyIORef' lookups (+ 1)
                    _ -> pure ()
                beStorage base payload}
        service <- newPrivileges tracked
        authorizeConnect service (Ordinary testAccount) "alpha" `shouldReturn` Right ()
        readIORef lookups `shouldReturn` 0
    it "resolves DDL qualifiers without crossing database boundaries" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE beta")
        let alpha = beWithDatabase base "alpha"
            beta = beWithDatabase base "beta"
        unselected <- beStatement base "CREATE TABLE alpha.t (id INT)"
        void unselected `shouldBe` Left "no database selected"
        mustRun (beStatement alpha "CREATE TABLE alpha.t (id INT, value INT)")
        duplicate <- beStatement alpha "CREATE TABLE t (id INT)"
        void duplicate `shouldSatisfy` either (const True) (const False)
        mustRun (beStatement alpha "INSERT INTO t (id, value) VALUES (1, 7)")
        mustRun (beStatement alpha "CREATE INDEX ON alpha.t (value)")
        mustRun (beStatement alpha "DROP INDEX ON alpha.t (value)")
        mustRun (beStatement alpha "ALTER TABLE alpha.t RENAME COLUMN value TO score")
        mustRun (beStatement alpha "ALTER TABLE alpha.t ALTER COLUMN score TYPE BIGINT")
        mustRun (beStatement alpha "ALTER TABLE alpha.t ALTER COLUMN score SET DEFAULT 9")
        mustRun (beStatement alpha "ALTER TABLE alpha.t ALTER COLUMN score SET NOT NULL")
        rows <- rowsOf (beStatement alpha "SELECT score FROM t")
        intColumn "score" rows `shouldBe` [7]
        crossed <- beStatement beta "DROP TABLE alpha.t"
        void crossed `shouldBe` Left "DDL target is outside the current database: alpha.t"
        mustRun (beStatement alpha "ALTER TABLE alpha.t DROP COLUMN score")
        mustRun (beStatement alpha "DROP TABLE alpha.t")
        catalog <- beCatalog alpha >>= either fail pure
        map tiTable catalog `shouldBe` []

    it "isolates domain catalogs by database and hides them from table lists" $ withIpcStorage $ do
        base <- ipcBackend
        unselected <- beStatement base "SHOW DOMAINS"
        void unselected `shouldBe` Left "no database selected"
        mustRun (beStatement base "CREATE DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE beta")
        let alpha = beWithDatabase base "alpha"
            beta = beWithDatabase base "beta"
        mustRun (beStatement alpha "CREATE DOMAIN code AS INT")
        mustRun (beStatement beta "CREATE DOMAIN code AS VARCHAR(3)")
        mustRun (beStatement alpha "CREATE TABLE typed (id code)")
        mustRun (beStatement beta "CREATE TABLE typed (id code)")
        mustRun (beStatement alpha "INSERT INTO typed (id) VALUES (1)")
        mustRun (beStatement beta "INSERT INTO typed (id) VALUES ('abc')")
        catalog <- beCatalog alpha >>= either fail pure
        map tiTable catalog `shouldBe` ["typed"]
        domains <- rowsOf (beStatement beta "SHOW DOMAINS")
        domains `shouldBe` [[("domain", VStr "code"), ("base_type", VStr "varchar(3)")]]
        refused <- beStatement beta "INSERT INTO typed (id) VALUES (1)"
        void refused `shouldSatisfy` either (const True) (const False)

    it "resolves nested domains only inside their own database" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE beta")
        let alpha = beWithDatabase base "alpha"
            beta = beWithDatabase base "beta"
        mustRun (beStatement alpha "CREATE DOMAIN label AS VARCHAR(3)")
        mustRun (beStatement alpha "CREATE DOMAIN product_label AS label")
        absent <- beStatement beta "CREATE DOMAIN product_label AS label"
        void absent `shouldBe` Left "unknown domain: label"
        mustRun (beStatement alpha "CREATE TABLE products (name product_label)")
        mustRun (beStatement alpha "INSERT INTO products (name) VALUES ('abc')")
        rowsOf (beStatement alpha "SELECT name FROM products") `shouldReturn` [[("name", VStr "abc")]]
        dependency <- beStatement alpha "DROP DOMAIN label"
        void dependency `shouldSatisfy` either (const True) (const False)

    it "keeps two databases apart" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE beta")
        let alpha = beWithDatabase base "alpha"
            beta = beWithDatabase base "beta"
        mustRun (beStatement alpha "CREATE TABLE t (id int)")
        mustRun (beStatement beta "CREATE TABLE t (id int)")
        mustRun (beStatement alpha "INSERT INTO t (id) VALUES (1)")
        mustRun (beStatement beta "INSERT INTO t (id) VALUES (2)")
        rowsA <- rowsOf (beStatement alpha "SELECT id FROM t")
        rowsB <- rowsOf (beStatement beta "SELECT id FROM t")
        intColumn "id" rowsA `shouldBe` [1]
        intColumn "id" rowsB `shouldBe` [2]

    it "runs two sessions at once without mixing their rows" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE beta")
        let alpha = beWithDatabase base "alpha"
            beta = beWithDatabase base "beta"
        mustRun (beStatement alpha "CREATE TABLE p (id int)")
        mustRun (beStatement beta "CREATE TABLE p (id int)")
        doneA <- newEmptyMVar
        doneB <- newEmptyMVar
        _ <- forkIO (writeRows alpha [1 .. 20] doneA)
        _ <- forkIO (writeRows beta [101 .. 120] doneB)
        outs <- sequence [takeMVar doneA, takeMVar doneB]
        lefts (concat outs) `shouldBe` []
        rowsA <- rowsOf (beStatement alpha "SELECT id FROM p")
        rowsB <- rowsOf (beStatement beta "SELECT id FROM p")
        intColumn "id" rowsA `shouldMatchList` [1 .. 20]
        intColumn "id" rowsB `shouldMatchList` [101 .. 120]

    it "shares a committed snapshot and keeps old versions immutable" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE versions (id INT PRIMARY KEY, value INT)")
        mustRun (beStatement alpha "INSERT INTO versions (id, value) VALUES (1, 10)")
        first <- beSnapshot alpha >>= either fail pure
        second <- beSnapshot alpha >>= either fail pure
        firstName <- evaluate first >>= makeStableName
        secondName <- evaluate second >>= makeStableName
        (firstName == secondName) `shouldBe` True
        mustRun (beStatement alpha "UPDATE versions SET value = 20 WHERE id = 1")
        latest <- beSnapshot alpha >>= either fail pure
        fmap tableRows (lookup "versions" first) `shouldBe` Just [[("id", VInt 1), ("value", VInt 10)]]
        fmap tableRows (lookup "versions" latest) `shouldBe` Just [[("id", VInt 1), ("value", VInt 20)]]
        mustRun (beStatement base "DROP DATABASE alpha")
        mustRun (beStatement base "CREATE DATABASE alpha")
        recreated <- beSnapshot alpha >>= either fail pure
        map fst recreated `shouldNotContain` ["versions"]

    it "commits an explicit transaction to the real storage" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "transaction-ipc"
        removeIfExists settings
        session <- newSession alpha (T.pack testDatabaseName) settings
        _ <- mustSql session "use alpha"
        _ <- mustSql session "create table t (id int)"
        _ <- mustSql session "begin"
        _ <- mustSql session "insert into t (id) values (1)"
        inside <- mustSql session "select * from t"
        intValues (qrRows inside) `shouldBe` [1]
        _ <- mustSql session "commit"
        rows <- rowsOf (beStatement alpha "SELECT id FROM t")
        intColumn "id" rows `shouldBe` [1]

    it "rolls back to a savepoint on the real storage" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "transaction-ipc-savepoint"
        removeIfExists settings
        session <- newSession alpha (T.pack testDatabaseName) settings
        _ <- mustSql session "use alpha"
        _ <- mustSql session "create table t (id int)"
        _ <- mustSql session "begin"
        _ <- mustSql session "insert into t (id) values (1)"
        _ <- mustSql session "savepoint spot"
        _ <- mustSql session "insert into t (id) values (2)"
        _ <- mustSql session "rollback to spot"
        inside <- mustSql session "select * from t"
        intValues (qrRows inside) `shouldBe` [1]
        _ <- mustSql session "commit"
        rows <- rowsOf (beStatement alpha "SELECT id FROM t")
        intColumn "id" rows `shouldBe` [1]

    it "merges disjoint row writes while retaining the old snapshot" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id int, value int)")
        mustRun (beStatement alpha "INSERT INTO items (id, value) VALUES (1, 10), (2, 20)")
        settings <- tempSettingsPath "transaction-ipc-rows"
        removeIfExists settings
        first <- newSession alpha "alpha" settings
        second <- newSession alpha "alpha" settings
        _ <- mustSql first "use alpha"
        _ <- mustSql second "use alpha"
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "update items set value = 11 where id = 1"
        _ <- mustSql second "update items set value = 22 where id = 2"
        _ <- mustSql first "commit"
        old <- mustSql second "select value from items where id = 1"
        intValues (qrRows old) `shouldBe` [10]
        _ <- mustSql second "commit"
        rows <- rowsOf (beStatement alpha "SELECT value FROM items ORDER BY id")
        intColumn "value" rows `shouldBe` [11, 22]

    it "rechecks a revoked wildcard grant before returning rows without listing other databases" $ withIpcStorage $ do
        base <- ipcBackend
        seedPrivilegeObjects base
        let backend = beWithDatabase base "test"
        mustRun (beStatement backend "INSERT INTO users (id) VALUES (1)")
        fmap void (beAccounts base (ReqAccountReset "alice" (testPasswordHash "Alice-Secret-1234"))) `shouldReturn` Right ()
        service <- newPrivileges base
        runPrivilegeCommand service (Root "root") "test" (GrantPrivilegesCommand ["select"] "*" "alice" False) `shouldReturn` Right ()
        revoke <- newIORef False
        -- | 在读取完成后模拟另一权限管理入口撤销授权
        let tracked current = current
                { beDatabases = fail "unexpected global catalog enumeration"
                , beReadTransaction = \budget token names key -> do
                    result <- beReadTransaction current budget token names key
                    armed <- readIORef revoke
                    when armed $
                        runPrivilegeCommand service (Root "root") "test" (RevokePrivilegesCommand ["select"] "*" "alice") `shouldReturn` Right ()
                    pure result
                , beWithDatabase = tracked . beWithDatabase current
                }
        settings <- tempSettingsPath "read-revoke"
        session <- newSession (tracked base) "root" settings
        authenticateSessionCoded session "alice" "Alice-Secret-1234" `shouldReturn` Right ()
        _ <- mustSql session "USE test"
        (qrRows <$> mustSql session "SELECT id FROM users") `shouldReturn` [[VInt 1]]
        writeIORef revoke True
        result <- runStatementCoded session "SELECT id FROM users"
        failureCode result `shouldBe` "forbidden"
        (qrRows <$> mustSql session "SELECT 42") `shouldReturn` [[VInt 42]]

    it "rejects oversized snapshots, permits smaller reads and reopens cleanly" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT)")
        mustRun (beStatement alpha "INSERT INTO items (id) VALUES (1), (2), (3)")
        settings <- tempSettingsPath "query-budget"
        session <- newSessionWith alpha "root" settings 224 (const (pure ()))
        _ <- mustSql session "USE alpha"
        failed <- runStatementCoded session "SELECT id FROM items"
        failureCode failed `shouldBe` "query_memory_limit"
        failureMessage failed `shouldBe` "query_memory_limit: snapshot"
        (qrRows <$> mustSql session "SELECT id FROM items LIMIT 2") `shouldReturn` [[VInt 1], [VInt 2]]
        closeConnection
        dir <- ipcDataDir
        opened <- localStorageLink (Just (dir ++ ".toml"))
        case opened of
            Left err -> expectationFailure err
            Right link -> setStorageLink link
        reopened <- ipcBackend
        current <- newSession (beWithDatabase reopened "alpha") "root" settings
        _ <- mustSql current "USE alpha"
        (qrRows <$> mustSql current "SELECT id FROM items") `shouldReturn` [[VInt 1], [VInt 2], [VInt 3]]

    it "releases a cancelled autocommit snapshot before the session is reused" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT)")
        started <- newEmptyMVar
        blocked <- newEmptyMVar
        finished <- newEmptyMVar
        -- | 在已有令牌的读取阶段等待取消
        let tracked backend = backend
                { beReadTransaction = \_ token _ _ -> putMVar started token >> takeMVar blocked
                , beWithDatabase = tracked . beWithDatabase backend
                }
        settings <- tempSettingsPath "read-cancel"
        session <- newSession (tracked alpha) "root" settings
        _ <- mustSql session "USE alpha"
        worker <- forkFinally (runStatementCoded session "SELECT id FROM items") (putMVar finished)
        token <- takeMVar started
        killThread worker
        timeout 2000000 (takeMVar finished) >>= (`shouldSatisfy` maybe False isLeft)
        fmap void (beReadTransaction alpha Nothing token [] Nothing) `shouldReturn` Left "transaction no longer exists"
        (qrRows <$> mustSql session "SELECT 42") `shouldReturn` [[VInt 42]]

    it "scopes read-only snapshots to nested sources and their domains without staging writes" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mapM_ (mustRun . beStatement alpha)
            [ "CREATE DOMAIN label AS VARCHAR(8)"
            , "CREATE DOMAIN nested AS label"
            , "CREATE TABLE products (name nested)"
            , "CREATE TABLE extras (id INT)"
            , "CREATE TABLE unrelated (id INT)"
            , "INSERT INTO products (name) VALUES ('abc')"
            ]
        snapshots <- newIORef []
        -- | 记录返回的结构并禁止走写事务入口
        let tracked backend =
                backend
                    { beBeginTransaction = \serializable sources -> do
                        result <- beBeginTransaction backend serializable sources
                        case result of
                            Right (Just token, db) -> modifyIORef' snapshots ((token, map fst db) :)
                            _ -> expectationFailure "expected a storage snapshot"
                        pure result
                    , beStageTransaction = \_ _ _ -> fail "unexpected lock request"
                    , bePreviewTransaction = \_ _ _ -> fail "unexpected commit preview"
                    , beCommitTransaction = \_ _ -> fail "unexpected write commit"
                    , beWithDatabase = tracked . beWithDatabase backend
                    }
        settings <- tempSettingsPath "read-scope"
        session <- newSession (tracked alpha) "root" settings
        _ <- mustSql session "USE alpha"
        (qrRows <$> mustSql session "SELECT 42") `shouldReturn` [[VInt 42]]
        rows <- mustSql session "SELECT name, (SELECT COUNT(*) FROM extras) AS n FROM alpha.products"
        qrRows rows `shouldBe` [[VStr "abc", VInt 0]]
        runStatementCoded session "SELECT 1 / 0 FROM products" >>= (`shouldSatisfy` isLeft)
        captured <- readIORef snapshots
        let typed = ["__system_domain_label", "__system_domain_nested", "products"]
        map snd captured `shouldBe` [typed, sort ("extras" : typed), []]
        forM_ captured $ \(token, _) ->
            fmap void (beReadTransaction alpha Nothing token [] Nothing) `shouldReturn` Left "transaction no longer exists"

    it "rejects a same-name replacement before finishing a read and releases the failed snapshot" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
            create = mustRun (beStatement alpha "CREATE TABLE items (id INT)")
        create
        mustRun (beStatement alpha "INSERT INTO items (id) VALUES (1)")
        captured <- newIORef ""
        -- | 在结果返回前换掉同名对象
        let tracked backend = backend
                { beFinishRead = \token -> do
                    writeIORef captured token
                    mustRun (beStatement alpha "DROP TABLE items")
                    create
                    beFinishRead backend token
                , beWithDatabase = tracked . beWithDatabase backend
                }
        settings <- tempSettingsPath "read-replace"
        session <- newSession (tracked alpha) "root" settings
        _ <- mustSql session "USE alpha"
        result <- runStatementCoded session "SELECT id FROM items"
        failureCode result `shouldBe` "serialization_failure"
        token <- readIORef captured
        token `shouldNotBe` ""
        fmap void (beReadTransaction alpha Nothing token [] Nothing) `shouldReturn` Left "transaction no longer exists"

    it "retains serializable read dependencies when an explicit transaction starts writing" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT)")
        mustRun (beStatement alpha "CREATE TABLE actions (id INT)")
        settings <- tempSettingsPath "read-then-write"
        session <- newSession alpha "root" settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE"
        _ <- mustSql session "SELECT id FROM items WHERE id = 1"
        _ <- mustSql session "INSERT INTO actions (id) VALUES (1)"
        mustRun (beStatement alpha "INSERT INTO items (id) VALUES (1)")
        result <- runStatementCoded session "COMMIT"
        failureCode result `shouldBe` "serialization_failure"
        _ <- mustSql session "ROLLBACK"
        (qrRows <$> mustSql session "SELECT id FROM actions") `shouldReturn` []

    it "reads only the requested snapshot row without caching it as a table" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT, name TEXT, age INT)")
        mustRun (beStatement alpha "INSERT INTO items (id, name, age) VALUES (1, 'one', 21), (2, 'two', 22)")
        readsSeen <- newIORef []
        -- | 在存储返回后核对实际行数和列名
        let tracked backend =
                backend
                    { beReadTransaction = \budget token names slice -> do
                        result <- beReadTransaction backend budget token names slice
                        let columns = [sort (map fst row) | Right tables <- [result], (_, table) <- tables, row <- tableRows table]
                        modifyIORef' readsSeen (++ [(slice, columns)])
                        pure result
                    , beWithDatabase = tracked . beWithDatabase backend
                    }
        settings <- tempSettingsPath "snapshot-point"
        removeIfExists settings
        session <- newSession (tracked alpha) (T.pack testDatabaseName) settings
        -- | 执行查询并核对完整结果
        let check sql rows = (qrRows <$> mustSql session sql) `shouldReturn` rows
        _ <- mustSql session "USE alpha"
        check "SELECT i.name FROM items i WHERE i.id = 1" [[VStr "one"]]
        check "SELECT name FROM items WHERE id = 3" []
        -- | 整数点查对应双闭的单键区间
        let point n = Just (SnapshotSlice (Just (SnapshotRange "id" (Just (VInt n, True)) (Just (VInt n, True)))) Nothing)
        readIORef readsSeen `shouldReturn` [(point 1, [["id", "name"]]), (point 3, [])]
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "SAVEPOINT before_point"
        check "SELECT name FROM items WHERE id = 1" [[VStr "one"]]
        check "SELECT age FROM items WHERE id = 2" [[VInt 22]]
        _ <- mustSql session "UPDATE items SET name = 'mine' WHERE id = 2"
        check "SELECT name FROM items WHERE id = 2" [[VStr "mine"]]
        _ <- mustSql session "ROLLBACK TO before_point"
        check "SELECT name FROM items WHERE id = 2" [[VStr "two"]]
        check "SELECT name FROM items ORDER BY id" [[VStr "one"], [VStr "two"]]
        _ <- mustSql session "COMMIT"
        (map fst <$> readIORef readsSeen) `shouldReturn` [point 1, point 3, point 1, point 2, point 2, Nothing]
        check "SELECT (SELECT COUNT(*) FROM items) AS n FROM items WHERE id = 1" [[VInt 2]]

    it "transfers only the target row for point writes and checks full unique edits" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT PRIMARY KEY, code INT UNIQUE, qty INT NOT NULL CHECK (qty > 0), total INT)")
        mustRun (beStatement alpha "INSERT INTO items (id, code, qty, total) VALUES (1, 10, 1, 0), (2, 20, 2, 0), (3, 30, 3, 0)")
        counts <- newIORef []
        writes <- newIORef []
        -- | 分别记录快照和提交预览传回的行数
        let record tables = modifyIORef' counts (++ [sum [length (tableRows t) | (_, t) <- tables]])
            -- | 切库后保留写入观察点
            tracked backend =
                backend
                    { beReadTransaction = \budget token names slice -> do
                        result <- beReadTransaction backend budget token names slice
                        mapM_ record result
                        pure result
                    , beStageTransaction = \token ops deps -> do
                        writeIORef writes ops
                        beStageTransaction backend token ops deps
                    , bePreviewTransaction = \token names partial -> do
                        result <- bePreviewTransaction backend token names partial
                        mapM_ (record . snd) result
                        pure result
                    , beWithDatabase = tracked . beWithDatabase backend
                    }
        settings <- tempSettingsPath "point-writes"
        session <- newSession (tracked alpha) (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "UPDATE items SET qty = qty + 3, total = qty + 1 WHERE id = 1"
        readIORef counts `shouldReturn` [1, 1]
        ops <- readIORef writes
        case ops of
            [TxnDelete "items" [1], TxnUpsert "items" [row]] -> lookup "total" row `shouldBe` Just (VInt 5)
            _ -> expectationFailure (show ops)
        _ <- mustSql session "DELETE FROM items WHERE id = 3"
        readIORef counts `shouldReturn` [1, 1, 1, 0]
        readIORef writes `shouldReturn` [TxnDelete "items" [3]]
        _ <- mustSql session "UPDATE items SET qty = 7 WHERE id = 99"
        readIORef writes `shouldReturn` []
        runStatementCoded session "UPDATE items SET qty = 0 WHERE id = 1" >>= (`shouldSatisfy` isLeft)
        runStatementCoded session "UPDATE items SET code = 20 WHERE id = 1" >>= (`shouldSatisfy` isLeft)
        _ <- mustSql session "UPDATE items SET code = 30 - code"
        (qrRows <$> mustSql session "SELECT id, code, qty, total FROM items")
            `shouldReturn` [[VInt 2, VInt 10, VInt 2, VInt 0], [VInt 1, VInt 20, VInt 4, VInt 5]]

    it "stages only appended rows and rechecks competing keys at commit" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        settings <- tempSettingsPath "append"
        transfers <- newIORef []
        writer <- newSession (trackTransfers transfers alpha) "root" settings
        other <- newSession alpha "root" settings
        let run = void . mustSql writer
            -- | 确认旧快照、补读和回滚后的行序
            ids = qrRows <$> mustSql writer "SELECT id FROM items"
        run "USE alpha"
        _ <- mustSql other "USE alpha"
        run "CREATE TABLE plain_items (id INT, code INT)"
        run "INSERT INTO plain_items (id,code) VALUES (3,7)"
        writeIORef transfers []
        run "INSERT INTO plain_items (id,code) VALUES (4,8),(5,9)"
        readIORef transfers `shouldReturn` [[], replicate 2 ["code","id"]]
        runStatementCoded writer "INSERT INTO plain_items (id,code) VALUES (6,10),(3,9)" >>= (`shouldSatisfy` isLeft)
        (qrRows <$> mustSql writer "SELECT id FROM plain_items") `shouldReturn` [[VInt n] | n <- [3,4,5]]
        run "CREATE TABLE items (id INT PRIMARY KEY, code INT)"
        run "CREATE INDEX ON items (code)"
        run "INSERT INTO items (id,code) VALUES (3,7),(1,7)"
        writeIORef transfers []
        run "INSERT INTO items (id,code) VALUES (4,7),(2,8)"
        readIORef transfers `shouldReturn` [[], replicate 2 ["code","id"]]
        forM_ ["(5,8),(5,9)", "(5,8),(3,9)"] $ \values -> do
            denied <- runStatementCoded writer ("INSERT INTO items (id,code) VALUES " <> values)
            failureMessage denied `shouldSatisfy` T.isInfixOf "UNIQUE"
        let initial = [[VInt n] | n <- [3,1,4,2]]
        run "BEGIN"
        _ <- mustSql other "INSERT INTO items (id,code) VALUES (5,9)"
        run "INSERT INTO items (id,code) VALUES (5,8),(6,8)"
        failureCode <$> runStatementCoded writer "COMMIT" `shouldReturn` "serialization_failure"
        ids `shouldReturn` (initial ++ [[VInt 5],[VInt 6]])
        run "ROLLBACK"
        (qrRows <$> mustSql writer "SELECT id FROM items WHERE code=9") `shouldReturn` [[VInt 5]]
        ids `shouldReturn` (initial ++ [[VInt 5]])
        run "CREATE TABLE logs (k INT)"
        run "INSERT INTO logs (k) VALUES (7),(7)"
        writeIORef transfers []
        run "INSERT INTO logs (k) VALUES (7),(8)"
        readIORef transfers `shouldReturn` [[], replicate 2 ["k"]]
        run "BEGIN"
        run "SAVEPOINT saved"
        run "INSERT INTO logs (k) VALUES (8),(9)"
        (qrRows <$> mustSql writer "SELECT k FROM logs") `shouldReturn` [[VInt n] | n <- [7,7,7,8,8,9]]
        run "ROLLBACK TO saved"
        run "COMMIT"
        (qrRows <$> mustSql writer "SELECT k FROM logs") `shouldReturn` [[VInt n] | n <- [7,7,7,8]]

    it "stages only matching rows and columns for ranges, id lists and duplicate unkeyed rows" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT PRIMARY KEY, qty INT, note TEXT)")
        mustRun (beStatement alpha "INSERT INTO items (id, qty, note) VALUES (3, 3, 'c'), (1, 1, 'a'), (2, 2, 'b'), (4, 4, 'd')")
        mustRun (beStatement alpha "CREATE TABLE logs (k INT, qty INT, note TEXT)")
        mustRun (beStatement alpha "INSERT INTO logs (k, qty, note) VALUES (1, 2, 'x'), (2, 3, 'y'), (1, 2, 'x'), (1, 2, 'z')")
        transfers <- newIORef []
        settings <- tempSettingsPath "batch-writes"
        session <- newSession (trackTransfers transfers alpha) (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "UPDATE items SET qty = qty + 1, qty = qty + 2 WHERE id >= 2 AND id < 4"
        _ <- mustSql session "DELETE FROM items WHERE id IN (4, 1, 4, 99)"
        _ <- mustSql session "UPDATE logs SET qty = qty + 5 WHERE k = 1"
        readIORef transfers `shouldReturn`
            [ replicate 2 ["id", "qty"], replicate 2 ["id", "note", "qty"]
            , replicate 2 ["id"], []
            , replicate 3 ["k", "qty"], replicate 3 ["k", "note", "qty"]
            ]
        failed <- runStatementCoded session "UPDATE items SET qty = 10 / (id - 2) WHERE id >= 2 AND id <= 3"
        failureMessage failed `shouldSatisfy` T.isInfixOf "division by zero"
        (qrRows <$> mustSql session "SELECT id, qty, note FROM items")
            `shouldReturn` [[VInt 3, VInt 6, VStr "c"], [VInt 2, VInt 5, VStr "b"]]
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "SAVEPOINT initial"
        _ <- mustSql session "DELETE FROM logs WHERE k = 1"
        (qrRows <$> mustSql session "SELECT note FROM logs") `shouldReturn` [[VStr "y"]]
        _ <- mustSql session "ROLLBACK TO initial"
        (qrRows <$> mustSql session "SELECT qty, note FROM logs")
            `shouldReturn` [[VInt 3, VStr "y"], [VInt 7, VStr "x"], [VInt 7, VStr "x"], [VInt 7, VStr "z"]]
        _ <- mustSql session "COMMIT"
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "UPDATE logs SET qty = qty + 2 WHERE k = 1"
        _ <- mustSql session "SAVEPOINT edited"
        _ <- mustSql session "DELETE FROM logs WHERE k = 1"
        _ <- mustSql session "ROLLBACK TO edited"
        _ <- mustSql session "COMMIT"
        (qrRows <$> mustSql session "SELECT qty, note FROM logs")
            `shouldReturn` [[VInt 3, VStr "y"], [VInt 9, VStr "x"], [VInt 9, VStr "x"], [VInt 9, VStr "z"]]

    it "restores partial deletes across savepoints and merges independent point writes" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT, qty INT)")
        mustRun (beStatement alpha "INSERT INTO items (id, qty) VALUES (1, 11), (2, 22), (3, 33)")
        settings <- tempSettingsPath "point-savepoints"
        session <- newSession alpha (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "SAVEPOINT original"
        _ <- mustSql session "DELETE FROM items WHERE id = 2"
        _ <- mustSql session "SAVEPOINT deleted"
        -- | 补读整表时按各保存点的原始行序合并
        let check values = (qrRows <$> mustSql session "SELECT qty FROM items") `shouldReturn` [[VInt n] | n <- values]
        check [11, 33]
        _ <- mustSql session "UPDATE items SET qty = 44 WHERE id = 1"
        _ <- mustSql session "ROLLBACK TO deleted"
        check [11, 33]
        _ <- mustSql session "ROLLBACK TO original"
        check [11, 22, 33]
        _ <- mustSql session "COMMIT"
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "UPDATE items SET qty = 45 WHERE id = 1"
        mustRun (beStatement alpha "UPDATE items SET qty = 55 WHERE id = 2")
        _ <- mustSql session "COMMIT"
        (qrRows <$> mustSql session "SELECT qty FROM items ORDER BY id") `shouldReturn` [[VInt 45], [VInt 55], [VInt 33]]

    it "keeps snapshot ranges in heap order with and without secondary indexes" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT, name TEXT, age INT)")
        mustRun (beStatement alpha "INSERT INTO items (id, name, age) VALUES (5, '丙', 3), (1, '乙', 2), (4, '甲', NULL), (2, '乙', 2), (3, NULL, 1)")
        readsSeen <- newIORef []
        -- | 只记录实际跨边界传回的列
        let tracked backend =
                backend
                    { beReadTransaction = \budget token names slice -> do
                        result <- beReadTransaction backend budget token names slice
                        writeIORef readsSeen [sort (map fst row) | Right tables <- [result], (_, table) <- tables, row <- tableRows table]
                        pure result
                    , beWithDatabase = tracked . beWithDatabase backend
                    }
        settings <- tempSettingsPath "snapshot-range"
        removeIfExists settings
        session <- newSession (tracked alpha) (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        -- | 核对行序以及过滤和投影后的传输量
        let check suffix ids columns = do
                (qrRows <$> mustSql session ("SELECT id FROM items " <> suffix)) `shouldReturn` [[VInt i] | i <- ids]
                readIORef readsSeen `shouldReturn` replicate (length ids) columns
            compareRanges = do
                check "WHERE age >= 2 AND age < 4 LIMIT 2" [5, 1] ["age", "id"]
                check "WHERE age > 1 AND age <= 2" [1, 2] ["age", "id"]
                check "WHERE age > 2 AND age < 2" [] []
                check "WHERE name = '乙'" [1, 2] ["id", "name"]
                check "WHERE name > '丙' AND name <= '乙'" [1, 2] ["id", "name"]
                check "WHERE id > 1 AND id <= 4" [4, 2, 3] ["id"]
        (qrRows <$> mustSql session "SELECT id FROM items WHERE age + 0 >= 2 AND age + 0 < 4 LIMIT 2")
            `shouldReturn` [[VInt 5], [VInt 1]]
        check "LIMIT 2" [5, 1] ["id"]
        check "LIMIT 0" [] []
        compareRanges
        mustRun (beStatement alpha "CREATE INDEX ON items (age)")
        mustRun (beStatement alpha "CREATE INDEX ON items (name)")
        compareRanges
        (qrRows <$> mustSql session "SELECT id FROM items WHERE age >= 1 ORDER BY age LIMIT 2") `shouldReturn` [[VInt 3], [VInt 1]]
        readIORef readsSeen `shouldReturn` replicate 4 ["age", "id"]
        runStatementCoded session "SELECT id FROM items WHERE 1 / (age - 2) > 0 LIMIT 1" >>= (`shouldSatisfy` isLeft)
        _ <- mustSql session "BEGIN"
        mustRun (beStatement alpha "UPDATE items SET age = 0 WHERE age = 2")
        compareRanges
        _ <- mustSql session "COMMIT"
        check "WHERE age = 2" [] []

    it "keeps old point reads across updates, rekeys and delete/reinsert" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT, name TEXT)")
        mustRun (beStatement alpha "INSERT INTO items (id, name) VALUES (1, 'one'), (2, 'two'), (3, 'three')")
        settings <- tempSettingsPath "snapshot-point-history"
        removeIfExists settings
        session <- newSession alpha (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "BEGIN"
        mustRun (beStatement alpha "UPDATE items SET name = 'changed' WHERE id = 1")
        mustRun (beStatement alpha "UPDATE items SET id = 4 WHERE id = 2")
        mustRun (beStatement alpha "DELETE FROM items WHERE id = 3")
        mustRun (beStatement alpha "INSERT INTO items (id, name) VALUES (3, 'new')")
        -- | 按快照对照改动前后的键
        let check key rows = (qrRows <$> mustSql session ("SELECT name FROM items WHERE id = " <> key)) `shouldReturn` rows
        check "1" [[VStr "one"]]
        check "2" [[VStr "two"]]
        check "3" [[VStr "three"]]
        check "4" []
        (qrRows <$> mustSql session "SELECT name FROM items ORDER BY id") `shouldReturn` [[VStr "one"], [VStr "two"], [VStr "three"]]
        _ <- mustSql session "COMMIT"
        check "1" [[VStr "changed"]]
        check "2" []
        check "3" [[VStr "new"]]
        check "4" [[VStr "two"]]

    it "loads snapshot columns on demand and upgrades them across savepoints" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE items (id INT, name TEXT, age INT)")
        mustRun (beStatement alpha "INSERT INTO items (id, name, age) VALUES (1, 'old', 21), (2, 'second', 22)")
        readRequests <- newIORef []
        -- \| 切库后继续记录事务实际读取列
        let tracked backend =
                backend
                    { beReadTransaction = \budget token names slice -> do
                        modifyIORef' readRequests (++ [names])
                        beReadTransaction backend budget token names slice
                    , beWithDatabase = tracked . beWithDatabase backend
                    }
        settings <- tempSettingsPath "lazy-snapshot-columns"
        removeIfExists settings
        session <- newSession (tracked alpha) (T.pack testDatabaseName) settings
        _ <- mustSql session "USE alpha"
        _ <- mustSql session "BEGIN"
        readIORef readRequests `shouldReturn` []
        _ <- mustSql session "SAVEPOINT before_read"
        mustRun (beStatement alpha "UPDATE items SET name = 'new' WHERE id = 1")
        first <- mustSql session "SELECT name FROM items"
        qrRows first `shouldBe` [[VStr "old"], [VStr "second"]]
        readIORef readRequests `shouldReturn` [[("items", Just ["name"])]]
        second <- mustSql session "SELECT name FROM items"
        qrRows second `shouldBe` qrRows first
        readIORef readRequests `shouldReturn` [[("items", Just ["name"])]]
        _ <- mustSql session "ROLLBACK TO before_read"
        expanded <- mustSql session "SELECT name, age FROM items"
        qrRows expanded `shouldBe` [[VStr "old", VInt 21], [VStr "second", VInt 22]]
        readIORef readRequests `shouldReturn` [[("items", Just ["name"])], [("items", Nothing)]]
        _ <- mustSql session "UPDATE items SET age = 99 WHERE id = 2"
        _ <- mustSql session "ROLLBACK TO before_read"
        restored <- mustSql session "SELECT name, age FROM items"
        qrRows restored `shouldBe` [[VStr "old", VInt 21], [VStr "second", VInt 22]]
        _ <- mustSql session "ROLLBACK"
        fresh <- mustSql session "SELECT name FROM items"
        qrRows fresh `shouldBe` [[VStr "new"], [VStr "second"]]
        mustRun (beStatement alpha "ALTER TABLE items RENAME COLUMN name TO title")
        stale <- runStatementCoded session "SELECT name FROM items"
        stale `shouldSatisfy` isLeft
        renamed <- mustSql session "SELECT title FROM items"
        qrRows renamed `shouldBe` [[VStr "new"], [VStr "second"]]

    it "refuses the second COMMIT on the real storage" $ withIpcStorage $ do
        base <- ipcBackend
        mustRun (beStatement base "CREATE DATABASE alpha")
        let alpha = beWithDatabase base "alpha"
        mustRun (beStatement alpha "CREATE TABLE users (id int, name text, age int)")
        mustRun (beStatement alpha "INSERT INTO users (id, name, age) VALUES (1, 'a', 21)")
        settings <- tempSettingsPath "transaction-ipc-conflict"
        removeIfExists settings
        first <- newSession alpha (T.pack testDatabaseName) settings
        second <- newSession alpha (T.pack testDatabaseName) settings
        _ <- mustSql first "use alpha"
        _ <- mustSql second "use alpha"
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "update users set age = 31 where id = 1"
        _ <- mustSql first "commit"
        denied <- runStatementCoded second "update users set age = 42 where id = 1"
        failureCode denied `shouldBe` "serialization_failure"
        failureMessage denied `shouldSatisfy` T.isInfixOf "row version changed"
        _ <- mustSql second "rollback"
        rows <- rowsOf (beStatement alpha "SELECT id, age FROM users")
        intColumn "id" rows `shouldBe` [1]
        intColumn "age" rows `shouldBe` [31]

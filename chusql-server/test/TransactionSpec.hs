{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module TransactionSpec (databaseGateSpec, transactionSpec) where

import ChuSQL.Core.Engine.Storage.IPC (TableInfo (..))
import ChuSQL.Core.Model (Table (..), TableIdentity (..), Value (..), pattern TInt, pattern TStr)
import ChuSQL.Core.Protocol (TxnOp (..))
import ChuSQL.Server.Backend (Backend (..), StatementResult (..), applyTransactionMemory, memoryBackend)
import ChuSQL.Server.Security (databaseSecurity, writeSecurity)
import ChuSQL.Server.Session (QueryResult (..), newSession, runStatementCoded)
import Control.Concurrent (forkFinally, killThread)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Control.Monad (forM_, void, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import ServerFixtures
import System.Timeout (timeout)
import Test.Hspec hiding (after, before)
import qualified Data.Text as T

-- 检查执行门、事务可见性和保存点。

-- 数据库执行门的并行、等待与取消回归。
databaseGateSpec :: Spec
databaseGateSpec = describe "database execution gates" $ do
    it "lets another database write while preserving same-database exclusion" $ do
        entered <- newEmptyMVar
        release <- newEmptyMVar
        done <- newEmptyMVar
        bracket (forkFinally (databaseSecurity [("gate_a", True)] (putMVar entered () >> takeMVar release)) (putMVar done)) killThread $ \_ -> do
            takeMVar entered
            timeout 1000000 (databaseSecurity [("gate_b", True)] (pure ())) `shouldReturn` Just ()
            timeout 50000 (databaseSecurity [("gate_a", False)] (pure ())) `shouldReturn` Nothing
            timeout 50000 (writeSecurity (pure ())) `shouldReturn` Nothing
            putMVar release ()
            result <- timeout 1000000 (takeMVar done)
            case result of Just (Right ()) -> pure (); _ -> expectationFailure "database writer failed to finish"
        timeout 1000000 (databaseSecurity [("gate_a", True)] (pure ())) `shouldReturn` Just ()
        timeout 1000000 (writeSecurity (pure ())) `shouldReturn` Just ()

    it "orders opposite dependency lists and releases cancelled waiters" $ do
        entered <- newEmptyMVar
        release <- newEmptyMVar
        done <- newEmptyMVar
        bracket (forkFinally (databaseSecurity [("gate_y", True), ("gate_x", False)] (putMVar entered () >> takeMVar release)) (putMVar done)) killThread $ \_ -> do
            takeMVar entered
            timeout 50000 (databaseSecurity [("gate_x", True), ("gate_y", False)] (pure ())) `shouldReturn` Nothing
            putMVar release ()
            result <- timeout 1000000 (takeMVar done)
            case result of Just (Right ()) -> pure (); _ -> expectationFailure "ordered writer failed to finish"
        timeout 1000000 (databaseSecurity [("gate_x", True), ("gate_y", True)] (pure ())) `shouldReturn` Just ()

-- | 显式事务用例
transactionSpec :: Spec
transactionSpec = describe "server transactions" $ do
    it "previews legacy duplicate deletion exactly as storage does" $ do
        let old = Table "legacy" [("id", TInt), ("name", TStr)] [[("id", VInt 1), ("name", VStr "first")], [("id", VInt 1), ("name", VStr "second")]] Nothing Nothing Nothing
        case applyTransactionMemory [TxnDelete "legacy" [1, 1]] [("legacy", old)] of
            Left err -> expectationFailure err
            Right db -> fmap tableRows (lookup "legacy" db) `shouldBe` Just [[("id", VInt 1), ("name", VStr "second")]]

    it "rechecks UNIQUE on merged rows before publishing any table" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "CREATE TABLE registrations (id INT PRIMARY KEY, username TEXT UNIQUE)"
        _ <- mustSql first "BEGIN"
        _ <- mustSql second "BEGIN"
        _ <- mustSql first "INSERT INTO registrations (id, username) VALUES (1, 'same')"
        _ <- mustSql second "INSERT INTO registrations (id, username) VALUES (2, 'same')"
        _ <- mustSql second "UPDATE users SET age = 99 WHERE id = 1"
        _ <- mustSql first "COMMIT"
        denied <- runStatementCoded second "COMMIT"
        failureCode denied `shouldBe` "serialization_failure"
        failureMessage denied `shouldBe` "UNIQUE: duplicate value in column username"
        _ <- mustSql second "ROLLBACK"
        sessionAge first 1 `shouldReturn` Just 21
        rows <- mustSql first "SELECT id FROM registrations"
        qrRows rows `shouldBe` [[VInt 1]]

    it "allows distinct unique values and multiple NULLs after merging" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "CREATE TABLE registrations (id INT PRIMARY KEY, username TEXT UNIQUE)"
        forM_ [first, second] $ \session -> void (mustSql session "BEGIN")
        _ <- mustSql first "INSERT INTO registrations (id, username) VALUES (1, 'one'), (3, NULL)"
        _ <- mustSql second "INSERT INTO registrations (id, username) VALUES (2, 'two'), (4, NULL)"
        _ <- mustSql first "COMMIT"
        _ <- mustSql second "COMMIT"
        rows <- mustSql first "SELECT COUNT(*) FROM registrations"
        qrRows rows `shouldBe` [[VInt 4]]

    forM_ ["SELECT id FROM test.users WHERE id = 1", "SELECT id FROM users WHERE EXISTS (SELECT id FROM users WHERE age > 0)"] $ \readSql ->
        it ("protects serializable read dependencies: " ++ T.unpack readSql) $ withTwoSessions $ \first second -> do
            _ <- mustSql first "CREATE TABLE actions (id INT PRIMARY KEY)"
            _ <- mustSql first "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE"
            _ <- mustSql first readSql
            _ <- mustSql first "INSERT INTO actions (id) VALUES (1)"
            _ <- mustSql second "INSERT INTO users (id, name, age) VALUES (7, 'new', 20)"
            denied <- runStatementCoded first "COMMIT"
            failureCode denied `shouldBe` "serialization_failure"
            _ <- mustSql first "ROLLBACK"
            rows <- mustSql second "SELECT COUNT(*) FROM actions"
            qrRows rows `shouldBe` [[VInt 0]]

    it "forgets rolled-back reads and ignores unrelated table changes" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "CREATE TABLE actions (id INT PRIMARY KEY)"
        _ <- mustSql first "START TRANSACTION ISOLATION LEVEL SERIALIZABLE"
        _ <- mustSql first "SAVEPOINT before_read"
        _ <- mustSql first "SELECT * FROM users"
        _ <- mustSql first "ROLLBACK TO before_read"
        _ <- mustSql first "INSERT INTO actions (id) VALUES (1)"
        _ <- mustSql second "UPDATE users SET age = 99 WHERE id = 1"
        _ <- mustSql first "COMMIT"
        rows <- mustSql second "SELECT COUNT(*) FROM actions"
        qrRows rows `shouldBe` [[VInt 1]]

    it "allows a serializable read-only snapshot to finish" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "BEGIN ISOLATION LEVEL SERIALIZABLE"
        _ <- mustSql first "SELECT * FROM users"
        _ <- mustSql second "UPDATE users SET age = 99 WHERE id = 1"
        void (mustSql first "COMMIT")

    forM_ [("another commit", True), ("an autocommit update", False)] $ \(label, transactional) ->
        it ("excludes " ++ label ++ " between conflict checking and publication") $ do
            db <- newMVar testDb
            settings <- tempSettingsPath "transaction-publication"
            removeIfExists settings
            armed <- newIORef False
            snapshots <- newIORef (0 :: Int)
            captured <- newEmptyMVar
            release <- newEmptyMVar
            secondSnapshot <- newEmptyMVar
            let
                -- 在首次提交取得快照后暂停发布。
                pausedBackend original =
                    original
                        { beWithDatabase = pausedBackend . beWithDatabase original
                        , beStatement = \sql -> do
                            enabled <- readIORef armed
                            when (enabled && not transactional && sql == "UPDATE users SET age = 32 WHERE id = 1") (putMVar secondSnapshot ())
                            beStatement original sql
                        , beSnapshot = do
                            result <- beSnapshot original
                            enabled <- readIORef armed
                            when enabled $ do
                                n <- atomicModifyIORef' snapshots (\count -> (count + 1, count))
                                when (n == 0) (putMVar captured () >> takeMVar release)
                                when (n == 1) (putMVar secondSnapshot ())
                            pure result
                        }
                backend = pausedBackend (memoryBackend testDatabaseName db)
            first <- newSession backend (T.pack testDatabaseName) settings
            second <- newSession backend (T.pack testDatabaseName) settings
            mapM_ (`mustSql` "USE test") [first, second]
            _ <- mustSql first "BEGIN"
            when transactional $ do
                _ <- mustSql second "BEGIN"
                void (mustSql second "UPDATE users SET age = 32 WHERE id = 1")
            _ <- mustSql first "UPDATE users SET age = 31 WHERE id = 1"
            writeIORef armed True
            firstDone <- newEmptyMVar
            secondDone <- newEmptyMVar
            bracket (forkFinally (runStatementCoded first "COMMIT") (putMVar firstDone)) killThread $ \_ -> do
                timeout 2000000 (takeMVar captured) `shouldReturn` Just ()
                bracket (forkFinally (runStatementCoded second (if transactional then "COMMIT" else "UPDATE users SET age = 32 WHERE id = 1")) (putMVar secondDone)) killThread $ \_ -> do
                    entered <- timeout 200000 (takeMVar secondSnapshot)
                    putMVar release ()
                    firstResult <- timeout 2000000 (takeMVar firstDone)
                    secondResult <- timeout 2000000 (takeMVar secondDone)
                    entered `shouldBe` Nothing
                    case firstResult of
                        Just (Right result) -> failureCode result `shouldBe` ""
                        _ -> expectationFailure "first commit did not complete"
                    case secondResult of
                        Just (Right result) -> failureCode result `shouldBe` (if transactional then "serialization_failure" else "")
                        _ -> expectationFailure "second commit did not complete"
            writeIORef armed False
            when transactional $ void (mustSql second "ROLLBACK")
            sessionAge first 1 `shouldReturn` Just (if transactional then 31 else 32)

    it "executes DISTINCT against the connection snapshot with output columns" $ withMemorySession $ \session -> do
        _ <- mustSql session "CREATE TABLE distinct_values (id INT, value INT)"
        _ <- mustSql session "INSERT INTO distinct_values (id,value) VALUES (1,7),(2,7),(3,8)"
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "UPDATE distinct_values SET value = 9 WHERE id = 3"
        result <- mustSql session "SELECT DISTINCT value FROM distinct_values ORDER BY 1"
        qrColumns result `shouldBe` ["value"]
        qrRows result `shouldBe` [[VInt 7], [VInt 9]]
        _ <- mustSql session "ROLLBACK"
        pure ()

    it "preserves concurrent changes in a large untouched table" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "CREATE TABLE untouched (id INT, value INT)"
        let values = T.intercalate "," [T.pack ("(" ++ show key ++ ",0)") | key <- [1 .. 5000 :: Int]]
        _ <- mustSql first ("INSERT INTO untouched (id,value) VALUES " <> values)
        _ <- mustSql first "BEGIN"
        _ <- mustSql first "UPDATE users SET age = 77 WHERE id = 1"
        _ <- mustSql second "UPDATE untouched SET value = 9 WHERE id = 5000"
        _ <- mustSql first "COMMIT"
        sessionAge first 1 `shouldReturn` Just 77
        result <- mustSql first "SELECT value FROM untouched WHERE id = 5000"
        qrRows result `shouldBe` [[VInt 9]]

    it "preserves staged row order for unsorted integer ids" $ withMemorySession $ \session -> do
        _ <- mustSql session "CREATE TABLE keys (id INT, value INT)"
        _ <- mustSql session "INSERT INTO keys (id,value) VALUES (7,0),(-3,0),(4,0)"
        _ <- mustSql session "BEGIN"
        _ <- mustSql session "UPDATE keys SET value = 1"
        _ <- mustSql session "COMMIT"
        result <- mustSql session "SELECT id FROM keys"
        qrRows result `shouldBe` [[VInt 7], [VInt (-3)], [VInt 4]]

    it "filters qualified memory tables and preserves other databases on writes" $ do
        let local = Table "users" [("id", TInt)] [[("id", VInt 1)]] Nothing Nothing Nothing
            otherTable = Table "users" [("id", TInt)] [[("id", VInt 2)]] Nothing Nothing Nothing
        ref <- newMVar [("test.users", local), ("other.users", otherTable)]
        let backend = memoryBackend "test" ref
        selected <- beStatement backend "SELECT id FROM users"
        fmap srRows selected `shouldBe` Right [[("id", VInt 1)]]
        tables <- beCatalog backend
        fmap (map tiTable) tables `shouldBe` Right ["users"]
        updated <- beStatement backend "UPDATE users SET id = 3"
        void updated `shouldBe` Right ()
        snapshot <- beSnapshot (memoryBackend "other" ref)
        fmap (map (tableRows . snd)) snapshot `shouldBe` Right [[[("id", VInt 2)]]]
    it "keeps catalog and snapshot identities stable across system views and replacements" $ do
        ref <- newMVar [("test.users", Table "users" [("id", TInt)] [] Nothing Nothing Nothing)]
        let backend = memoryBackend "test" ref
        first <- beCatalog backend
        fmap (map tiIdentity) first `shouldBe` Right [Just (TableIdentity 1 1)]
        _ <- beSnapshot (beWithDatabase backend "system")
        saved <- beSnapshot backend
        fmap (map (tableIdentity . snd)) saved `shouldBe` Right [Just (TableIdentity 1 1)]
        mustRun (beStatement backend "DROP TABLE users")
        mustRun (beStatement backend "CREATE TABLE users (id INT)")
        replaced <- beCatalog backend
        fmap (map tiIdentity) replaced `shouldBe` Right [Just (TableIdentity 1 2)]
    it "preserves memory schema versions in catalogs and snapshots" $ do
        ref <- newMVar []
        let backend = memoryBackend "test" ref
        void <$> beStatement backend "CREATE TABLE versioned (id INT)" `shouldReturn` Right ()
        first <- beCatalog backend
        fmap (map tiSchemaVersion) first `shouldBe` Right [Just 1]
        void <$> beStatement backend "ALTER TABLE versioned ADD COLUMN extra TEXT" `shouldReturn` Right ()
        void <$> beStatement backend "ALTER TABLE versioned DROP COLUMN extra" `shouldReturn` Right ()
        current <- beCatalog backend
        snapshot <- beSnapshot backend
        fmap (map tiSchemaVersion) current `shouldBe` Right [Just 3]
        fmap (map (tableSchemaVersion . snd)) snapshot `shouldBe` Right [Just 3]
    it "rejects cross-database reads and writes including nested queries" $ withMemorySession $ \session -> do
        mapM_
            ( \query -> do
                result <- runStatementCoded session query
                failureMessage result `shouldSatisfy` T.isInfixOf "outside the current database"
            )
            [ "SELECT DISTINCT age FROM other.users"
            , "SELECT * FROM other.users"
            , "UPDATE other.users SET age = 1"
            , "DELETE FROM other.users"
            , "INSERT INTO other.users (id) VALUES (99)"
            , "SELECT * FROM users WHERE id IN (SELECT id FROM other.users)"
            , "SELECT other.users.id FROM users"
            ]
        void (mustSql session "BEGIN")
        result <- runStatementCoded session "SELECT * FROM other.users"
        failureMessage result `shouldSatisfy` T.isInfixOf "outside the current database"
        void (mustSql session "ROLLBACK")
    it "redacts malformed password statements through the session" $ withMemorySession $ \session -> do
        result <- runStatementCoded session "ALTER USER alice IDENTIFIED BY 'private-secret' trailing"
        failureMessage result `shouldSatisfy` T.isInfixOf "syntax"
        failureMessage result `shouldSatisfy` (not . T.isInfixOf "private-secret")
    it "resolves current database qualifiers for memory DDL" $ withMemorySession $ \session -> do
        _ <- mustSql session "CREATE TABLE test.qualified (id INT)"
        _ <- mustSql session "ALTER TABLE test.qualified ADD COLUMN value INT DEFAULT 8"
        _ <- mustSql session "INSERT INTO qualified (id) VALUES (1)"
        rows <- mustSql session "SELECT value FROM test.qualified"
        intValues (qrRows rows) `shouldBe` [8]
        void (mustSql session "DROP TABLE test.qualified")

    it "uses domain columns in snapshot transactions and rejects domain DDL" $ withMemorySession $ \session -> do
        _ <- mustSql session "create domain code as int"
        _ <- mustSql session "create table typed (id code)"
        _ <- mustSql session "begin"
        alterDenied <- runStatementCoded session "alter domain code set not null"
        failureMessage alterDenied `shouldBe` "DDL is not allowed in a transaction"
        denied <- runStatementCoded session "drop domain code"
        failureMessage denied `shouldBe` "DDL is not allowed in a transaction"
        _ <- mustSql session "insert into typed (id) values (7)"
        _ <- mustSql session "commit"
        rows <- mustSql session "select id from typed"
        intValues (qrRows rows) `shouldBe` [7]

    it "rejects stale transaction writes after a domain constraint changes" $ withTwoSessions $ \writer administrator -> do
        void (mustSql administrator "CREATE DOMAIN quantity AS INT")
        void (mustSql administrator "CREATE DOMAIN nested AS quantity")
        void (mustSql administrator "CREATE TABLE domain_items (id INT, qty nested)")
        void (mustSql writer "BEGIN")
        void (mustSql writer "INSERT INTO domain_items (id, qty) VALUES (1, 0)")
        void (mustSql administrator "ALTER DOMAIN quantity ADD CHECK (VALUE > 0)")
        refused <- runStatementCoded writer "COMMIT"
        failureCode refused `shouldBe` "serialization_failure"
        void (mustSql writer "ROLLBACK")
        rows <- mustSql administrator "SELECT qty FROM domain_items"
        qrRows rows `shouldBe` []
        void (mustSql writer "BEGIN")
        void (mustSql writer "INSERT INTO domain_items (id, qty) VALUES (2, 2)")
        void (mustSql writer "COMMIT")
        saved <- mustSql administrator "SELECT qty FROM domain_items"
        intValues (qrRows saved) `shouldBe` [2]

    it "keeps uncommitted rows invisible to other sessions until COMMIT" $ withTwoSessions $ \writer reader -> do
        _ <- mustSql writer "begin"
        _ <- mustSql writer "insert into users (id, name, age) values (6, 'six', 26)"
        sessionIds writer `shouldReturn` [1, 2, 3, 4, 5, 6]
        sessionIds reader `shouldReturn` [1, 2, 3, 4, 5]
        _ <- mustSql writer "commit"
        ids <- sessionIds writer
        ids `shouldMatchList` [1, 2, 3, 4, 5, 6]
        seen <- sessionIds reader
        seen `shouldMatchList` [1, 2, 3, 4, 5, 6]

    it "drops every change on ROLLBACK" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "insert into users (id, name, age) values (6, 'six', 26)"
        _ <- mustSql session "update users set age = 99 where id = 1"
        _ <- mustSql session "delete from users where id = 2"
        rollback <- mustSql session "rollback"
        qrRowCount rollback `shouldBe` 0
        kept <- sessionIds session
        kept `shouldMatchList` [1, 2, 3, 4, 5]

    it "commits the whole write set at once" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "insert into users (id, name, age) values (6, 'six', 26)"
        _ <- mustSql session "update users set age = 99 where id = 1"
        _ <- mustSql session "delete from users where id = 2"
        _ <- mustSql session "commit"
        ids <- sessionIds session
        ids `shouldMatchList` [1, 3, 4, 5, 6]
        sessionAge session 1 `shouldReturn` Just 99

    it "rejects DDL inside a transaction and takes it after ROLLBACK" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        denied <- runStatementCoded session "create table blocked (id int)"
        failureMessage denied `shouldBe` "DDL is not allowed in a transaction"
        _ <- mustSql session "rollback"
        _ <- mustSql session "create table fresh (id int)"
        _ <- mustSql session "insert into fresh (id) values (1)"
        rows <- mustSql session "select * from fresh"
        qrRowCount rows `shouldBe` 1

    it "does not start a transaction when its snapshot cannot be read" $ do
        ref <- newMVar testDb
        settings <- tempSettingsPath "snapshot-failure"
        let base = memoryBackend testDatabaseName ref
            -- \| 保留测试后端并让快照读取失败
            failing name =
                (beWithDatabase base name)
                    { beSnapshot = pure (Left "data page unreadable")
                    , beWithDatabase = failing
                    }
        session <- newSession (failing testDatabaseName) (T.pack testDatabaseName) settings
        void (mustSql session "USE test")
        result <- runStatementCoded session "BEGIN"
        failureMessage result `shouldBe` "data page unreadable"
        late <- runStatementCoded session "COMMIT"
        failureMessage late `shouldBe` "no transaction in progress"

    it "refuses nested BEGIN and COMMIT outside a transaction" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        nested <- runStatementCoded session "begin"
        failureMessage nested `shouldBe` "already in a transaction"
        _ <- mustSql session "rollback"
        late <- runStatementCoded session "commit"
        failureMessage late `shouldBe` "no transaction in progress"

    it "rejects UPDATE constraints without changing or ending the transaction" $ withMemorySession $ \session -> do
        _ <- mustSql session "CREATE TABLE constrained_updates (id INT PRIMARY KEY, qty INT NOT NULL UNIQUE)"
        _ <- mustSql session "INSERT INTO constrained_updates (id, qty) VALUES (1, 2), (2, 3)"
        _ <- mustSql session "BEGIN"
        mapM_
            ( \(query, marker) -> do
                result <- runStatementCoded session query
                failureMessage result `shouldSatisfy` T.isInfixOf marker
            )
            [ ("UPDATE constrained_updates SET qty = NULL WHERE id = 1", "NOT NULL")
            , ("UPDATE constrained_updates SET qty = 3 WHERE id = 1", "UNIQUE")
            , ("UPDATE constrained_updates SET id = 2 WHERE id = 1", "UNIQUE")
            ]
        unchanged <- mustSql session "SELECT qty FROM constrained_updates ORDER BY id"
        intValues (qrRows unchanged) `shouldBe` [2, 3]
        _ <- mustSql session "UPDATE constrained_updates SET qty = qty + 1"
        _ <- mustSql session "COMMIT"
        committed <- mustSql session "SELECT qty FROM constrained_updates ORDER BY id"
        intValues (qrRows committed) `shouldBe` [3, 4]

    it "does not switch database inside a transaction" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        denied <- runStatementCoded session "use other"
        failureMessage denied `shouldBe` "cannot switch database inside a transaction"

    it "refuses COMMIT when another session changed the same row" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "update users set age = 31 where id = 1"
        _ <- mustSql second "update users set age = 42 where id = 1"
        _ <- mustSql first "commit"
        denied <- runStatementCoded second "commit"
        failureCode denied `shouldBe` "serialization_failure"
        failureMessage denied `shouldBe` "write conflict on table users, id 1"
        -- 事务保留：回滚之后看到的还是先提交的那个值
        _ <- mustSql second "rollback"
        sessionAge second 1 `shouldReturn` Just 31

    it "refuses COMMIT when the row was deleted meanwhile" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "delete from users where id = 2"
        _ <- mustSql second "update users set age = 42 where id = 2"
        _ <- mustSql first "commit"
        denied <- runStatementCoded second "commit"
        failureMessage denied `shouldBe` "write conflict on table users, id 2"
        _ <- mustSql second "rollback"
        ids <- sessionIds second
        ids `shouldMatchList` [1, 3, 4, 5]

    it "refuses COMMIT when deleting a row that changed meanwhile" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "update users set age = 31 where id = 3"
        _ <- mustSql second "delete from users where id = 3"
        _ <- mustSql first "commit"
        denied <- runStatementCoded second "commit"
        failureMessage denied `shouldBe` "write conflict on table users, id 3"
        _ <- mustSql second "rollback"
        sessionAge second 3 `shouldReturn` Just 31

    it "refuses COMMIT when another session inserted the same id" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "insert into users (id, name, age) values (7, 'seven', 27)"
        _ <- mustSql second "insert into users (id, name, age) values (7, 'other', 70)"
        _ <- mustSql first "commit"
        denied <- runStatementCoded second "commit"
        failureMessage denied `shouldBe` "write conflict on table users, id 7"
        _ <- mustSql second "rollback"
        ids <- sessionIds second
        ids `shouldMatchList` [1, 2, 3, 4, 5, 7]

    it "keeps other sessions' rows untouched when the write sets do not overlap" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "insert into users (id, name, age) values (6, 'six', 26)"
        _ <- mustSql first "update users set age = 31 where id = 1"
        _ <- mustSql second "update users set age = 42 where id = 2"
        _ <- mustSql first "commit"
        _ <- mustSql second "commit"
        sessionAge second 1 `shouldReturn` Just 31
        sessionAge second 2 `shouldReturn` Just 42
        ids <- sessionIds second
        ids `shouldMatchList` [1, 2, 3, 4, 5, 6]

    it "lets both sessions delete the same row" $ withTwoSessions $ \first second -> do
        _ <- mustSql first "begin"
        _ <- mustSql second "begin"
        _ <- mustSql first "delete from users where id = 4"
        _ <- mustSql second "delete from users where id = 4"
        _ <- mustSql first "commit"
        _ <- mustSql second "commit"
        ids <- sessionIds second
        ids `shouldMatchList` [1, 2, 3, 5]

    it "keeps the work before a savepoint and drops the work after it" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "update users set age = 31 where id = 1"
        _ <- mustSql session "savepoint spot"
        _ <- mustSql session "insert into users (id, name, age) values (6, 'six', 26)"
        _ <- mustSql session "delete from users where id = 2"
        _ <- mustSql session "rollback to spot"
        inside <- sessionIds session
        inside `shouldMatchList` [1, 2, 3, 4, 5]
        sessionAge session 1 `shouldReturn` Just 31
        _ <- mustSql session "commit"
        ids <- sessionIds session
        ids `shouldMatchList` [1, 2, 3, 4, 5]
        sessionAge session 1 `shouldReturn` Just 31

    it "lets a savepoint be used again after rolling back to it" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "insert into users (id, name, age) values (6, 'six', 26)"
        _ <- mustSql session "savepoint spot"
        _ <- mustSql session "insert into users (id, name, age) values (7, 'seven', 27)"
        _ <- mustSql session "rollback to spot"
        _ <- mustSql session "insert into users (id, name, age) values (8, 'eight', 28)"
        ids <- sessionIds session
        ids `shouldMatchList` [1, 2, 3, 4, 5, 6, 8]

    it "drops the savepoints above the one rolled back to" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "savepoint one"
        _ <- mustSql session "savepoint two"
        _ <- mustSql session "rollback to one"
        missing <- runStatementCoded session "rollback to two"
        failureMessage missing `shouldBe` "no such savepoint: two"

    it "drops a released savepoint and the ones after it" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "savepoint one"
        _ <- mustSql session "savepoint two"
        released <- mustSql session "release one"
        qrRowCount released `shouldBe` 0
        first <- runStatementCoded session "rollback to one"
        failureMessage first `shouldBe` "no such savepoint: one"
        second <- runStatementCoded session "rollback to two"
        failureMessage second `shouldBe` "no such savepoint: two"

    it "clears the savepoints on COMMIT" $ withMemorySession $ \session -> do
        _ <- mustSql session "begin"
        _ <- mustSql session "savepoint spot"
        _ <- mustSql session "commit"
        missing <- runStatementCoded session "rollback to spot"
        failureMessage missing `shouldBe` "no transaction in progress"

    it "needs a transaction and a known name for savepoints" $ withMemorySession $ \session -> do
        outside <- runStatementCoded session "savepoint spot"
        failureMessage outside `shouldBe` "no transaction in progress"
        _ <- mustSql session "begin"
        unknown <- runStatementCoded session "rollback to nowhere"
        failureMessage unknown `shouldBe` "no such savepoint: nowhere"
        gone <- runStatementCoded session "release nowhere"
        failureMessage gone `shouldBe` "no such savepoint: nowhere"

    it "needs a current database to start" $ do
        db <- newMVar testDb
        settings <- tempSettingsPath "transaction-bare"
        removeIfExists settings
        session <- newSession (memoryBackend testDatabaseName db) (T.pack testDatabaseName) settings
        result <- runStatementCoded session "begin"
        failureMessage result `shouldBe` "no database selected"

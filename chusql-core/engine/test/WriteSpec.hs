{-# LANGUAGE LambdaCase #-}

module WriteSpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement)
import ChuSQL.Core.Engine.Storage (MonadStorage (..))
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (..))
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Control.Monad (void)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Test.Hspec
import TestDatabase

-- 写入、模式变更与约束。

-- | 执行 SQL 并提取每行的值
vals :: Database -> String -> Either String [[Value]]
vals db input = fmap (map (map snd)) (parseStatement input >>= rowsOf . runStatement db)

-- | 运行写入、模式变更与约束测试
spec :: Spec
spec = do
    describe "Memory storage batches" $ do
        -- \| 检查批量操作结果并取出用户行
        let userRows action db = do
                (result, changed) <- runMemoryStorage action db
                void result
                tableRows <$> lookupTable changed "users"
        it "appends in order and deletes only matching integer keys" $ do
            let extra = [[("id", VInt 4)], [("id", VNull)], [], [("id", VInt 5)]]
                appended = users{tableRows = tableRows users ++ extra}
            userRows (insertMany "users" extra) testDB `shouldBe` Right (tableRows appended)
            userRows (deleteKeys "users" [4, 2, 3, 2, 99]) [("users", appended)]
                `shouldBe` Right (take 1 (tableRows users) ++ drop 1 extra)
        it "skips empty batches and reports a missing target on the first row" $ do
            userRows (insertMany "missing" []) testDB `shouldBe` Right (tableRows users)
            userRows (insertMany "missing" [[]]) testDB `shouldBe` Left "unknown table: missing"

    describe "ChuSQL.Core.Engine (INSERT)" $ do
        it "parses a simple INSERT" $ do
            parseStatement "INSERT INTO users (name, age) VALUES ('Dave', 22)"
                `shouldBe` Right (Insert "users" ["name", "age"] [[LitStr "Dave", LitInt 22]])

        it "executes INSERT and adds a row at the end" $ do
            case runStatement testDB (Insert "users" ["name", "age"] [[LitStr "Dave", LitInt 22]]) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name", "age"] "users" Nothing))
                        `shouldBe` Right
                            [ [("name", VStr "Alice"), ("age", VInt 25)]
                            , [("name", VStr "Bob"), ("age", VInt 17)]
                            , [("name", VStr "Carol"), ("age", VInt 30)]
                            , [("name", VStr "Dave"), ("age", VInt 22)]
                            ]

        it "does not modify the original database" $ do
            case runStatement testDB (Insert "users" ["name", "age"] [[LitStr "Dave", LitInt 22]]) of
                Left err -> expectationFailure err
                Right (_, _) -> do
                    rowsOf (runStatement testDB (makeSelect ["name"] "users" Nothing))
                        `shouldSatisfy` \case
                            Right rows -> length rows == 3
                            Left _ -> False

        it "returns Left when column count does not match value count" $ do
            runStatement testDB (Insert "users" ["name", "age"] [[LitStr "Dave"]])
                `shouldSatisfy` isLeft

        it "returns Left when a value has the wrong type for comparison" $ do
            runStatement testDB (Insert "users" ["name"] [[Col "other"]])
                `shouldSatisfy` isLeft
        it "writes id column to index and queries it back" $ do
            case parseStatement "INSERT INTO users (id, name, age) VALUES (42, 'Zoe', 20)" >>= runStatement testDB of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (parseStatement "SELECT name FROM users WHERE id = 42" >>= runStatement db')
                        `shouldBe` Right [[("name", VStr "Zoe")]]

        it "inserts all rows of a multi-row INSERT" $ do
            case parseStatement "INSERT INTO users (id, name, age) VALUES (7, 'A', 1), (8, 'B', 2)" >>= runStatement testDB of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (parseStatement "SELECT name FROM users WHERE age < 3" >>= runStatement db')
                        `shouldBe` Right [[("name", VStr "A")], [("name", VStr "B")]]
                    runStatement testDB (Insert "users" ["id", "name"] [[LitInt 1, LitStr "A"], [LitInt 2]])
                        `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (INDEX)" $ do
        it "parses CREATE INDEX and DROP INDEX" $ do
            parseStatement "CREATE INDEX ON users (age)"
                `shouldBe` Right (CreateIndex "users" "age")
            parseStatement "DROP INDEX ON users (age)"
                `shouldBe` Right (DropIndex "users" "age")

        it "rejects an index on an unknown column" $ do
            (parseStatement "CREATE INDEX ON users (nope)" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an index on an unknown table" $ do
            (parseStatement "CREATE INDEX ON nope (age)" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "accepts index DDL in the memory storage (no-op there)" $ do
            rowsOf (parseStatement "CREATE INDEX ON users (age)" >>= runStatement testDB)
                `shouldBe` Right []
            rowsOf (parseStatement "DROP INDEX ON users (age)" >>= runStatement testDB)
                `shouldBe` Right []

    describe "ChuSQL.Core.Engine (DROP COLUMN)" $ do
        it "parses ALTER TABLE ... DROP COLUMN case-insensitively" $ do
            parseStatement "ALTER TABLE users DROP COLUMN age"
                `shouldBe` Right (DropColumn "users" "age")
            parseStatement "alter table users drop column age"
                `shouldBe` Right (DropColumn "users" "age")

        it "after execution the column definition and every row cell are gone, other columns untouched" $ do
            case runStatement testDB (DropColumn "users" "age") of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    case lookup "users" db' of
                        Nothing -> expectationFailure "users table is gone"
                        Just t -> do
                            map fst (tableCols t) `shouldBe` ["id", "name"]
                            tableRows t `shouldSatisfy` all (all (\(k, _) -> k /= "age"))
                            let rowCountBefore = maybe 0 (length . tableRows) (lookup "users" testDB)
                            length (tableRows t) `shouldBe` rowCountBefore
                            tableRows t `shouldBe` map (filter ((/= "age") . fst)) (maybe [] tableRows (lookup "users" testDB))

        it "unknown column or unknown table reports an error" $ do
            (parseStatement "ALTER TABLE users DROP COLUMN nope" >>= runStatement testDB)
                `shouldSatisfy` isLeft
            (parseStatement "ALTER TABLE nope DROP COLUMN age" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "the built-in id column cannot be dropped (the UI locates a row by it)" $ do
            (parseStatement "ALTER TABLE users DROP COLUMN id" >>= runStatement testDB)
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (DELETE)" $ do
        it "parses DELETE with WHERE" $ do
            parseStatement "DELETE FROM users WHERE age < 18"
                `shouldBe` Right (Delete "users" (Just (Lt (Col "age") (LitInt 18))))

        it "parses DELETE without WHERE" $ do
            parseStatement "DELETE FROM users"
                `shouldBe` Right (Delete "users" Nothing)

        it "executes DELETE with WHERE, removing matching rows" $ do
            case runStatement testDB (Delete "users" (Just (Lt (Col "age") (LitInt 18)))) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name"] "users" Nothing))
                        `shouldBe` Right
                            [ [("name", VStr "Alice")]
                            , [("name", VStr "Carol")]
                            ]

        it "executes DELETE without WHERE, removing all rows" $ do
            case runStatement testDB (Delete "users" Nothing) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name"] "users" Nothing))
                        `shouldBe` Right []

        it "returns Left when WHERE references an unknown column" $ do
            runStatement testDB (Delete "users" (Just (Gt (Col "unknown") (LitInt 18))))
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (UPDATE)" $ do
        it "parses UPDATE with WHERE" $ do
            parseStatement "UPDATE users SET age = 26 WHERE name = 'Alice'"
                `shouldBe` Right
                    ( Update
                        "users"
                        [("age", LitInt 26)]
                        (Just (Eq (Col "name") (LitStr "Alice")))
                    )

        it "parses UPDATE without WHERE" $ do
            parseStatement "UPDATE users SET age = 26"
                `shouldBe` Right
                    (Update "users" [("age", LitInt 26)] Nothing)

        it "parses multiple assignments" $ do
            parseStatement "UPDATE users SET age = 26, name = 'Dave'"
                `shouldBe` Right
                    ( Update
                        "users"
                        [("age", LitInt 26), ("name", LitStr "Dave")]
                        Nothing
                    )

        it "executes UPDATE with WHERE, modifying matching rows" $ do
            case runStatement testDB (Update "users" [("age", LitInt 99)] (Just (Eq (Col "name") (LitStr "Alice")))) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name", "age"] "users" Nothing))
                        `shouldBe` Right
                            [ [("name", VStr "Alice"), ("age", VInt 99)]
                            , [("name", VStr "Bob"), ("age", VInt 17)]
                            , [("name", VStr "Carol"), ("age", VInt 30)]
                            ]

        it "executes UPDATE without WHERE, modifying all rows" $ do
            case runStatement testDB (Update "users" [("age", LitInt 0)] Nothing) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name", "age"] "users" Nothing))
                        `shouldBe` Right
                            [ [("name", VStr "Alice"), ("age", VInt 0)]
                            , [("name", VStr "Bob"), ("age", VInt 0)]
                            , [("name", VStr "Carol"), ("age", VInt 0)]
                            ]

        it "applies multiple assignments to each row" $ do
            case runStatement testDB (Update "users" [("age", LitInt 99), ("name", LitStr "X")] Nothing) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["name", "age"] "users" Nothing))
                        `shouldBe` Right
                            [ [("name", VStr "X"), ("age", VInt 99)]
                            , [("name", VStr "X"), ("age", VInt 99)]
                            , [("name", VStr "X"), ("age", VInt 99)]
                            ]

        it "returns Left when WHERE references an unknown column" $ do
            runStatement testDB (Update "users" [("age", LitInt 0)] (Just (Gt (Col "unknown") (LitInt 1))))
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (CREATE TABLE)" $ do
        it "creates a table in memory" $ do
            case runStatement testDB (CreateTable "newt" [("id", TInt), ("name", TStr)]) of
                Left err -> expectationFailure err
                Right (db', _) -> do
                    rowsOf (runStatement db' (makeSelect ["*"] "newt" Nothing))
                        `shouldBe` Right []

        it "rejects creating an existing table" $ do
            runStatement testDB (CreateTable "users" [("id", TInt)])
                `shouldSatisfy` isLeft

        it "rejects duplicate column names" $ do
            runStatement testDB (CreateTable "dup" [("id", TInt), ("id", TStr)])
                `shouldSatisfy` isLeft

        it "rejects empty column list at parse time" $ do
            parseStatement "CREATE TABLE t ()"
                `shouldSatisfy` isLeft
        it "parses DROP TABLE" $ do
            parseStatement "DROP TABLE users"
                `shouldBe` Right (DropTable "users")

        it "drops a table in memory" $ do
            case runStatement testDB (DropTable "users") of
                Left e -> expectationFailure e
                Right (db', _) -> do
                    runStatement db' (makeSelect ["*"] "users" Nothing)
                        `shouldSatisfy` isLeft

        it "rejects dropping a nonexistent table" $ do
            runStatement testDB (DropTable "nope")
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (NULL)" $ do
        -- rows：在给定库上跑 SQL 取结果行
        let rows db input = parseStatement input >>= rowsOf . runStatement db
            seeded = either (const testDB) fst (parseStatement "INSERT INTO users (id, name) VALUES (9, 'Nine')" >>= runStatement testDB)

        it "parses IS NULL and IS NOT NULL" $ do
            parseStatement "SELECT name FROM users WHERE age IS NULL"
                `shouldBe` Right (makeSelect ["name"] "users" (Just (IsNull (Col "age"))))
            parseStatement "SELECT name FROM users WHERE age IS NOT NULL"
                `shouldBe` Right (makeSelect ["name"] "users" (Just (IsNotNull (Col "age"))))

        it "fills omitted columns with NULL" $ do
            rows seeded "SELECT name FROM users WHERE age IS NULL"
                `shouldBe` Right [[("name", VStr "Nine")]]

        it "IS NOT NULL drops NULL rows" $ do
            vals seeded "SELECT name FROM users WHERE age IS NOT NULL"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "compares nothing with NULL" $ do
            vals seeded "SELECT name FROM users WHERE age = NULL" `shouldBe` Right []
            vals seeded "SELECT name FROM users WHERE NULL IS NULL" `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"], [VStr "Nine"]]

        it "keeps NULL through three-valued AND/OR" $ do
            vals seeded "SELECT name FROM users WHERE age > 18 OR age IS NULL"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"], [VStr "Nine"]]
            vals seeded "SELECT name FROM users WHERE age > 18 AND age < 30"
                `shouldBe` Right [[VStr "Alice"]]

        it "propagates NULL through arithmetic and projection" $ do
            vals seeded "SELECT age + 1 FROM users WHERE name = 'Nine'" `shouldBe` Right [[VNull]]
            vals seeded "SELECT age * 2 FROM users WHERE name = 'Nine'" `shouldBe` Right [[VNull]]

    describe "ChuSQL.Core.Engine (TYPES)" $ do
        it "checks rounded decimal precision, finite values and domains" $ do
            coerceValue (CDecimal 4 2) (VFloat 99.994) `shouldBe` Right (VDecimal 99.99)
            mapM_
                (\value -> coerceValue (CDecimal 4 2) value `shouldSatisfy` isLeft)
                [VFloat 99.995, VFloat (-99.995), VInt 100, VFloat (0 / 0), VFloat (1 / 0)]
            coerceValue (CDecimal 2 0) (VFloat 2.5) `shouldBe` Right (VDecimal 2)
            coerceValue (CDomain "amount" (CDecimal 4 2)) (VInt 100) `shouldSatisfy` isLeft
            coerceValue (CDecimal 309 0) (VInt 1) `shouldSatisfy` isLeft
        it "rounds decimal ties in base ten and keeps exact integer inputs" $ do
            mapM_
                (\(input, expected) -> coerceValue (CDecimal 4 2) (VFloat input) `shouldBe` Right (VDecimal expected))
                [(0.545, 0.54), (0.555, 0.56), (-0.545, -0.54), (-0.555, -0.56)]
            mapM_
                (\value -> coerceValue (CDecimal 21 2) (VInt value) `shouldBe` Right (VDecimal (fromIntegral value)))
                [9007199254740993, minBound, maxBound]
        it "preserves decimal arithmetic, casts and ties beyond Double precision" $ do
            vals testDB "SELECT 0.1 + 0.2 = 0.3, 123456789012345678901234567890.12 + 0.01, 0.1 * 0.2, 1.0 / 8"
                `shouldBe` Right [[VBool True, VDecimal 123456789012345678901234567890.13, VDecimal 0.02, VDecimal 0.125]]
            vals testDB "SELECT CAST(9007199254740993.125 AS DECIMAL(18,2)), CAST(-9007199254740993.135 AS NUMERIC(18,2)), CAST(NULL AS INT)"
                `shouldBe` Right [[VDecimal 9007199254740993.12, VDecimal (-9007199254740993.14), VNull]]
            vals testDB "SELECT CAST(CAST('9007199254740993.12' AS DECIMAL(18,2)) AS TEXT), CAST('是' AS CHAR)"
                `shouldBe` Right [[VStr "9007199254740993.12", VStr "是"]]
            vals testDB "SELECT CAST(SUM(CAST(id AS DECIMAL(8,2))) AS BIGINT) FROM users"
                `shouldBe` Right [[VInt 6]]
        it "checks integer widths and character limits without truncation" $ do
            vals testDB "SELECT CAST(-32768 AS SMALLINT), CAST(2147483647 AS INT), CAST(-9223372036854775808 AS BIGINT), CAST('ab' AS CHAR(3))"
                `shouldBe` Right [[VInt (-32768), VInt 2147483647, VInt minBound, VStr "ab"]]
            mapM_
                (\source -> vals testDB ("SELECT " ++ source) `shouldSatisfy` isLeft)
                [ "CAST(32768 AS SMALLINT)", "CAST(-2147483649 AS INT)", "CAST(9223372036854775808 AS BIGINT)"
                , "CAST(2.1 AS INT)", "CAST('中文' AS CHAR)", "CAST('1e99999999' AS DECIMAL)"
                , "CAST(99.995 AS DECIMAL(4,2))", "CAST(NULL AS DECIMAL(2,3))", "CAST(1 AS missing)"
                , "9223372036854775807 + 1", "1.0 / 0.0"
                ]
        it "rejects invalid decimal definitions and overflowing defaults" $ do
            mapM_
                (\query -> (parseStatement query >>= runStatement testDB) `shouldSatisfy` isLeft)
                ["CREATE TABLE bad (v DECIMAL(2,3))", "CREATE TABLE bad (v DECIMAL(309,0))", "CREATE TABLE bad (v DECIMAL(2,0) DEFAULT 100)"]
        it "does not expose password input in syntax errors" $ do
            let query = "ALTER USER alice IDENTIFIED BY 'never-expose-this' trailing"
            parseStatement query `shouldSatisfy` either (\err -> "syntax" `isInfixOf` err && not ("never-expose-this" `isInfixOf` err)) (const False)
        it "rejects arbitrary prefixes for unqualified schema columns" $ do
            resolveColumn "intruder.id" [("id", TInt)] `shouldSatisfy` isLeft
            resolveColumn "wrong.u.id" [("id", TInt)] `shouldSatisfy` isLeft
            mapM_
                (\query -> (parseStatement query >>= runStatement testDB) `shouldSatisfy` isLeft)
                ["SELECT wrong.users.id FROM users", "SELECT wrong.u.id FROM users u", "SELECT users.id FROM users JOIN orders ON wrong.users.id = orders.user_id"]
        it "preserves untyped NULL through derived tables and CTEs" $ do
            mapM_
                (\query -> rowsOf (parseStatement query >>= runStatement testDB) `shouldBe` Right [[("answer", VNull)]])
                [ "SELECT d.n + 1 AS answer FROM (SELECT NULL AS n) d"
                , "SELECT d.n AND TRUE AS answer FROM (SELECT NULL AS n) d"
                , "WITH t AS (SELECT NULL AS n) SELECT t.n + 1 AS answer FROM t"
                , "SELECT d.n + 1 AS answer FROM (SELECT x.n FROM (SELECT NULL AS n) x) d"
                ]
        -- withTable：先建表，返回新库
        let withTable ddl = either (const testDB) fst (parseStatement ddl >>= runStatement testDB)

        it "parses every column type" $ do
            parseStatement "CREATE TABLE t (a bigint, b smallint, c varchar(5), d char(2), e float, f double, g decimal(6,2), h date, i timestamp, j blob, k bool)"
                `shouldBe` Right
                    ( CreateTable
                        "t"
                        [ ("a", plainColumn CBigInt)
                        , ("b", plainColumn CSmallInt)
                        , ("c", plainColumn (CVarchar 5))
                        , ("d", plainColumn (CChar 2))
                        , ("e", plainColumn CFloat)
                        , ("f", plainColumn CDouble)
                        , ("g", plainColumn (CDecimal 6 2))
                        , ("h", plainColumn CDate)
                        , ("i", plainColumn CTimestamp)
                        , ("j", plainColumn CBlob)
                        , ("k", plainColumn CBool)
                        ]
                    )
            fmap snd (domainSql [] ["CREATE TABLE t (a nope)"]) `shouldBe` Left "unknown domain: nope"

        it "reads and writes float literals" $ do
            vals testDB "SELECT 1.5 + 1" `shouldBe` Right [[VDecimal 2.5]]
            vals testDB "SELECT 1 / 2, 1.0 / 2" `shouldBe` Right [[VInt 0, VDecimal 0.5]]

        it "stores dates, timestamps and blobs as validated strings" $ do
            let db = withTable "CREATE TABLE typed (id int, d date, ts timestamp, p blob)"
            case parseStatement "INSERT INTO typed (id, d, ts, p) VALUES (1, DATE '2024-01-02', TIMESTAMP '2024-01-02 03:04:05', X'4869')" >>= runStatement db of
                Left e -> expectationFailure e
                Right (db', _) -> do
                    vals db' "SELECT d FROM typed" `shouldBe` Right [[VStr "2024-01-02"]]
                    vals db' "SELECT p FROM typed" `shouldBe` Right [[VStr "4869"]]
            runStatement db (Insert "typed" ["d"] [[LitStr "not-a-date"]])
                `shouldSatisfy` either (isInfixOf "date") (const False)

        it "rejects values that do not fit the column" $ do
            let db = withTable "CREATE TABLE sized (id int, code varchar(3), d date)"
            runStatement db (Insert "sized" ["code"] [[LitStr "toolong"]])
                `shouldSatisfy` either (isInfixOf "longer") (const False)
            runStatement db (Insert "sized" ["d"] [[LitInt 5]])
                `shouldSatisfy` isLeft

    describe "foreign keys" $ do
        it "rejects missing or incompatible parent keys and protects dependencies" $ do
            let setup = ["CREATE TABLE owners (id INT PRIMARY KEY, code TEXT UNIQUE, label TEXT)"]
                child = "CREATE TABLE pets (id INT PRIMARY KEY, owner TEXT REFERENCES owners(code))"
            mapM_ (\ddl -> domainSql [] (setup ++ [ddl]) `shouldSatisfy` isLeft)
                [ "CREATE TABLE pets (owner INT REFERENCES absent(id))"
                , "CREATE TABLE pets (owner INT REFERENCES owners(code))"
                , "CREATE TABLE pets (owner TEXT REFERENCES owners(label))"
                , "CREATE TABLE pets (owner TEXT REFERENCES owners(code) ON DELETE CASCADE)"
                ]
            mapM_ (\sql -> domainSql [] (setup ++ [child, sql]) `shouldSatisfy` isLeft)
                [ "DROP TABLE owners", "ALTER TABLE owners DROP COLUMN code"
                , "ALTER TABLE owners RENAME COLUMN code TO name"
                , "INSERT INTO pets (id, owner) VALUES (1, 'missing')"
                ]
        it "cascades only through actually removed parents and keeps null references" $ do
            let setup =
                    [ "CREATE TABLE p (id INT PRIMARY KEY)"
                    , "CREATE TABLE c (id INT PRIMARY KEY, pid INT REFERENCES p(id) ON DELETE CASCADE)"
                    , "CREATE TABLE leaf (id INT, cid INT REFERENCES c(id) ON DELETE CASCADE)"
                    , "INSERT INTO p (id) VALUES (1), (2)"
                    , "INSERT INTO c (id, pid) VALUES (10, 1), (20, 2)"
                    , "INSERT INTO leaf (id, cid) VALUES (1, 10), (2, 20), (3, NULL)"
                    ]
            fmap snd (domainSql [] (setup ++ ["DELETE FROM p WHERE id = 1", "SELECT id FROM leaf ORDER BY id"]))
                `shouldBe` Right [[("id", VInt 2)], [("id", VInt 3)]]

    describe "ChuSQL.Core.Engine (CONSTRAINTS)" $ do
        -- withTable：先建表，返回新库
        let withTable ddl = either (const testDB) fst (parseStatement ddl >>= runStatement testDB)
            -- step：执行一条语句，失败就返回原库
            step db input = either (const db) fst (parseStatement input >>= runStatement db)

        it "rejects omitting a NOT NULL column without a default" $ do
            let db = withTable "CREATE TABLE nn (id int NOT NULL, name str)"
            runStatement db (Insert "nn" ["name"] [[LitStr "x"]])
                `shouldSatisfy` either (isInfixOf "NOT NULL") (const False)
            runStatement db (Insert "nn" ["id"] [[LitNull]])
                `shouldSatisfy` either (isInfixOf "NOT NULL") (const False)

        it "fills the DEFAULT when a column is omitted" $ do
            let db = withTable "CREATE TABLE dft (id int, tag str DEFAULT 'x')"
            vals (step db "INSERT INTO dft (id) VALUES (1)") "SELECT tag FROM dft" `shouldBe` Right [[VStr "x"]]

        it "assigns AUTO_INCREMENT values" $ do
            let db = step (withTable "CREATE TABLE ai (id int AUTO_INCREMENT PRIMARY KEY, name str)") "INSERT INTO ai (name) VALUES ('a'), ('b')"
            vals db "SELECT id FROM ai" `shouldBe` Right [[VInt 1], [VInt 2]]

        it "rejects duplicates in a UNIQUE column" $ do
            let db = step (withTable "CREATE TABLE uq (id int UNIQUE, name str)") "INSERT INTO uq (id, name) VALUES (1, 'a')"
            runStatement db (Insert "uq" ["id", "name"] [[LitInt 1, LitStr "b"]])
                `shouldSatisfy` either (isInfixOf "UNIQUE") (const False)

        it "enforces CHECK constraints" $ do
            let db = withTable "CREATE TABLE ck (age int CHECK (age > 0))"
            runStatement db (Insert "ck" ["age"] [[LitInt (-1)]])
                `shouldSatisfy` either (isInfixOf "CHECK") (const False)
            vals (step db "INSERT INTO ck (age) VALUES (5)") "SELECT age FROM ck" `shouldBe` Right [[VInt 5]]

        it "validates CHECK types and row-only expressions before creating an empty table" $ do
            mapM_
                (\ddl -> (parseStatement ddl >>= runStatement testDB) `shouldSatisfy` isLeft)
                [ "CREATE TABLE invalid_ck (age int CHECK (age + 1))"
                , "CREATE TABLE invalid_ck (age int CHECK (length(age) > 0))"
                , "CREATE TABLE invalid_ck (age int CHECK (missing(age) > 0))"
                , "CREATE TABLE invalid_ck (age int CHECK (COUNT(*) > 0))"
                , "CREATE TABLE invalid_ck (age int CHECK (EXISTS (SELECT 1)))"
                , "CREATE TABLE invalid_ck (age int CHECK (unknown > 0))"
                ]

        it "validates added CHECKs against existing and new column types" $ do
            let db = withTable "CREATE TABLE add_ck (name text)"
                run input = parseStatement input >>= runStatement db
            run "ALTER TABLE add_ck ADD COLUMN age int CHECK (length(age) > 0)"
                `shouldSatisfy` isLeft
            run "ALTER TABLE add_ck ADD COLUMN age int CHECK (name > 0)"
                `shouldSatisfy` isLeft
            case run "ALTER TABLE add_ck ADD COLUMN age int CHECK (age > length(name))" of
                Left err -> expectationFailure err
                Right (updated, _) -> do
                    vals (step updated "INSERT INTO add_ck (name, age) VALUES ('ab', 3)") "SELECT age FROM add_ck"
                        `shouldBe` Right [[VInt 3]]
                    (parseStatement "INSERT INTO add_ck (name, age) VALUES ('ab', 1)" >>= runStatement updated)
                        `shouldSatisfy` either (isInfixOf "CHECK") (const False)

    describe "ChuSQL.Core.Engine (ALTER TABLE)" $ do
        -- run：在给定库上执行语句
        let run db input = parseStatement input >>= runStatement db
            -- withTable：先建表，返回新库
            withTable ddl = either (const testDB) fst (parseStatement ddl >>= runStatement testDB)
            -- step：执行一条语句，失败就返回原库
            step db input = either (const db) fst (run db input)

        it "ADD COLUMN fills existing rows with the default or NULL" $ do
            let seeded = step (withTable "CREATE TABLE ac (id int)") "INSERT INTO ac (id) VALUES (1)"
                withDefault = step seeded "ALTER TABLE ac ADD COLUMN tag str DEFAULT 'n'"
                withNull = step seeded "ALTER TABLE ac ADD COLUMN note str"
            vals withDefault "SELECT tag FROM ac" `shouldBe` Right [[VStr "n"]]
            vals withNull "SELECT note FROM ac" `shouldBe` Right [[VNull]]

        it "rejects ADD COLUMN NOT NULL without a default on a non-empty table" $ do
            let seeded = step (withTable "CREATE TABLE ac2 (id int)") "INSERT INTO ac2 (id) VALUES (1)"
            run seeded "ALTER TABLE ac2 ADD COLUMN req int NOT NULL" `shouldSatisfy` isLeft
            vals (step (withTable "CREATE TABLE ac3 (id int)") "ALTER TABLE ac3 ADD COLUMN req int NOT NULL") "SELECT * FROM ac3" `shouldBe` Right []

        it "RENAME COLUMN moves the data to the new name" $ do
            let seeded = step (withTable "CREATE TABLE rn (id int, name str)") "INSERT INTO rn (id, name) VALUES (1, 'a')"
                renamed = step seeded "ALTER TABLE rn RENAME COLUMN name TO label"
            vals renamed "SELECT label FROM rn" `shouldBe` Right [[VStr "a"]]
            run renamed "SELECT name FROM rn" `shouldSatisfy` isLeft
            run seeded "ALTER TABLE rn RENAME COLUMN nope TO other" `shouldSatisfy` isLeft

        it "ALTER COLUMN TYPE re-reads the stored values" $ do
            let seeded = step (withTable "CREATE TABLE ty (id int)") "INSERT INTO ty (id) VALUES (7)"
                widened = step seeded "ALTER TABLE ty ALTER COLUMN id TYPE bigint"
            vals widened "SELECT id FROM ty" `shouldBe` Right [[VInt 7]]
            let texty = step (withTable "CREATE TABLE ty2 (name str)") "INSERT INTO ty2 (name) VALUES ('x')"
            run texty "ALTER TABLE ty2 ALTER COLUMN name TYPE int" `shouldSatisfy` isLeft

        it "rejects structural changes that invalidate CHECKs even on empty tables" $ do
            let empty = withTable "CREATE TABLE checked_ddl (name text, qty int CHECK (qty > length(name)))"
                filled = step empty "INSERT INTO checked_ddl (name, qty) VALUES ('ab', 3)"
            mapM_
                ( \(db, expected) -> do
                    run db "ALTER TABLE checked_ddl DROP COLUMN name" `shouldSatisfy` isLeft
                    run db "ALTER TABLE checked_ddl RENAME COLUMN name TO label" `shouldSatisfy` isLeft
                    run db "ALTER TABLE checked_ddl ALTER COLUMN name TYPE int" `shouldSatisfy` isLeft
                    run db "ALTER TABLE checked_ddl ALTER COLUMN qty TYPE text" `shouldSatisfy` isLeft
                    vals db "SELECT name, qty FROM checked_ddl"
                        `shouldBe` Right expected
                )
                [(empty, []), (filled, [[VStr "ab", VInt 3]])]
            case run filled "ALTER TABLE checked_ddl DROP COLUMN qty" of
                Left err -> expectationFailure err
                Right (remaining, _) -> vals remaining "SELECT name FROM checked_ddl" `shouldBe` Right [[VStr "ab"]]
            run filled "ALTER TABLE checked_ddl ALTER COLUMN qty TYPE bigint" `shouldSatisfy` isRight

        it "rejects type changes that invalidate defaults or key capabilities" $ do
            let defaults = withTable "CREATE TABLE default_ddl (name text DEFAULT 'hello')"
                keys = withTable "CREATE TABLE key_ddl (qty int UNIQUE)"
            run defaults "ALTER TABLE default_ddl ALTER COLUMN name TYPE int" `shouldSatisfy` isLeft
            run keys "ALTER TABLE key_ddl ALTER COLUMN qty TYPE LIST<Int>" `shouldSatisfy` isLeft

        it "ALTER COLUMN SET/DROP DEFAULT changes what omitted columns get" $ do
            let base = withTable "CREATE TABLE df (id int, tag str)"
                withDefault = step base "ALTER TABLE df ALTER COLUMN tag SET DEFAULT 'y'"
                dropped = step withDefault "ALTER TABLE df ALTER COLUMN tag DROP DEFAULT"
            vals (step withDefault "INSERT INTO df (id) VALUES (1)") "SELECT tag FROM df" `shouldBe` Right [[VStr "y"]]
            vals (step dropped "INSERT INTO df (id) VALUES (2)") "SELECT tag FROM df" `shouldBe` Right [[VNull]]

        it "ALTER COLUMN SET/DROP NOT NULL checks the stored rows" $ do
            let nulls = step (withTable "CREATE TABLE nl (id int, tag str)") "INSERT INTO nl (id) VALUES (1)"
                strict = step (withTable "CREATE TABLE nl2 (id int, tag str NOT NULL)") "INSERT INTO nl2 (id, tag) VALUES (1, 'a')"
            run nulls "ALTER TABLE nl ALTER COLUMN tag SET NOT NULL" `shouldSatisfy` isLeft
            run nulls "ALTER TABLE nl ALTER COLUMN tag DROP NOT NULL" `shouldSatisfy` isRight
            run strict "ALTER TABLE nl2 ALTER COLUMN tag DROP NOT NULL" `shouldSatisfy` isRight

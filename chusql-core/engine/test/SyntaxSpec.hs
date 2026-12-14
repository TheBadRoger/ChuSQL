module SyntaxSpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement)
import ChuSQL.Core.Engine.Error (ErrorCategory (..), errorCategory, errorCode)
import ChuSQL.Core.Engine.Semantic (check, prepare)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Test.Hspec
import TestDatabase

-- 语法、名称解析与语义检查。

-- | 运行语法、名称解析与语义检查测试
spec :: Spec
spec = do
    describe "REVOKE GRANT OPTION FOR" $ do
        it "parses object privileges and rejects membership options" $ do
            parseStatement "REVOKE GRANT OPTION FOR SELECT, UPDATE ON users FROM alice"
                `shouldBe` Right (RevokeGrantOption ["SELECT", "UPDATE"] "users" "alice")
            parseStatement "REVOKE GRANT OPTION FOR reader FROM alice" `shouldSatisfy` either (const True) (const False)

    describe "identity syntax" $ do
        it "parses role and user attributes with their aliases" $ do
            parseStatement "ALTER ROLE worker LOGIN SUPERUSER ENABLED" `shouldBe` Right (AlterIdentity "worker" [("login", True), ("superuser", True), ("enabled", True)])
            parseStatement "ALTER USER worker NOLOGIN NOSUPERUSER DISABLED" `shouldBe` Right (AlterIdentity "worker" [("login", False), ("superuser", False), ("enabled", False)])
            parseStatement "ALTER ROLE worker IDENTIFIED BY 'Pass123!'" `shouldBe` Right (AlterUser "worker" "Pass123!")
            parseStatement "SHOW ROLES" `shouldBe` Right ShowRoles
        it "rejects empty unknown and repeated attributes" $ do
            parseStatement "ALTER ROLE worker" `shouldSatisfy` isLeft
            parseStatement "ALTER USER worker ACTIVE" `shouldSatisfy` isLeft
            prepare [] (AlterIdentity "worker" [("login", True), ("login", False)]) `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine.Syntax.Parser" $ do
        it "resolves table-qualified columns inside database-qualified tables" $ do
            let db = [("sales.users", users)]
            rowsOf (parseStatement "SELECT users.name FROM sales.users WHERE users.id = 1" >>= runStatement db)
                `shouldBe` Right [[("name", VStr "Alice")]]
            rowsOf (parseStatement "SELECT sales.users.name FROM sales.users WHERE sales.users.id = 1" >>= runStatement db)
                `shouldBe` Right [[("name", VStr "Alice")]]
            let related = [("sales.users", users), ("sales.orders", orders)]
            rowsOf (parseStatement "SELECT sales.users.name FROM sales.users WHERE EXISTS (SELECT orders.id FROM sales.orders WHERE orders.user_id = sales.users.id)" >>= runStatement related)
                `shouldBe` Right [[("name", VStr "Alice")], [("name", VStr "Bob")]]
            rowsOf (parseStatement "SELECT sales.users.name FROM sales.users WHERE EXISTS (SELECT orders.id FROM sales.orders WHERE orders.user_id = intruder.users.id)" >>= runStatement related)
                `shouldSatisfy` either (isInfixOf "unknown column") (const False)

        it "derives the column prefix when the session schema is scoped to one database" $ do
            let scoped = [("users", users)]
            rowsOf (parseStatement "SELECT sales.users.name FROM sales.users WHERE sales.users.id = 1" >>= runStatement scoped)
                `shouldBe` Right [[("name", VStr "Alice")]]
            rowsOf (parseStatement "SELECT users.name FROM users WHERE users.id = 1" >>= runStatement scoped)
                `shouldBe` Right [[("name", VStr "Alice")]]

        it "derives the database prefix for a bare table name" $ do
            let catalog = [("sales.users", users)]
            rowsOf (parseStatement "SELECT name FROM users WHERE users.id = 1" >>= runStatement catalog)
                `shouldBe` Right [[("name", VStr "Alice")]]
            rowsOf (parseStatement "SELECT users.name FROM sales.users WHERE users.id = 1" >>= runStatement catalog)
                `shouldBe` Right [[("name", VStr "Alice")]]

        it "keeps derived prefixes short in joins" $ do
            let catalog = [("sales.users", users), ("sales.orders", orders)]
            fmap
                (map (map snd))
                (parseStatement "SELECT users.name, orders.product FROM sales.users JOIN sales.orders ON users.id = orders.user_id" >>= rowsOf . runStatement catalog)
                `shouldBe` Right [[VStr "Alice", VStr "Book"], [VStr "Alice", VStr "Cup"], [VStr "Bob", VStr "Pen"]]

        it "writes through the derived table key" $ do
            let scoped = [("users", users)]
            case parseStatement "UPDATE sales.users SET age = 26 WHERE id = 1" >>= runStatement scoped of
                Left err -> expectationFailure err
                Right (db', _) ->
                    rowsOf (runStatement db' (makeSelect ["age"] "users" (Just (Eq (Col "id") (LitInt 1)))))
                        `shouldBe` Right [[("age", VInt 26)]]

        it "rejects an ambiguous derived table name" $ do
            let catalog = [("sales.users", users), ("other.users", users)]
            (parseStatement "SELECT name FROM users" >>= rowsOf . runStatement catalog)
                `shouldSatisfy` either (isInfixOf "ambiguous table") (const False)

        it "parses database lifecycle statements" $ do
            map (fmap show . parseStatement) ["CREATE DATABASE sales", "DROP DATABASE sales", "USE sales", "SHOW DATABASES"]
                `shouldBe` map Right ["CreateDatabase \"sales\"", "DropDatabase \"sales\"", "UseDatabase \"sales\"", "ShowDatabases"]

        it "parses qualified tables for reads and writes" $ do
            parseStatement "SELECT * FROM sales.items" `shouldBe` Right (makeSelect ["*"] "sales.items" Nothing)
            parseStatement "INSERT INTO sales.items (id) VALUES (1)" `shouldBe` Right (Insert "sales.items" ["id"] [[LitInt 1]])
            parseStatement "CREATE TABLE sales.items (id int)" `shouldBe` Right (CreateTable "sales.items" [("id", TInt)])
            parseStatement "DROP TABLE sales.items" `shouldBe` Right (DropTable "sales.items")

        it "parses multiple columns" $ do
            parseStatement "SELECT name, age FROM users"
                `shouldBe` Right (makeSelect ["name", "age"] "users" Nothing)

        it "parses WHERE with >" $ do
            parseStatement "SELECT name FROM users WHERE age > 18"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Gt (Col "age") (LitInt 18)))
                    )

        it "parses AND" $ do
            parseStatement "SELECT name FROM users WHERE age > 18 AND age < 30"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        ( Just
                            ( And
                                (Gt (Col "age") (LitInt 18))
                                (Lt (Col "age") (LitInt 30))
                            )
                        )
                    )

        it "parses OR" $ do
            parseStatement "SELECT name FROM users WHERE age < 18 OR age > 60"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        ( Just
                            ( Or
                                (Lt (Col "age") (LitInt 18))
                                (Gt (Col "age") (LitInt 60))
                            )
                        )
                    )

        it "is case-insensitive for keywords" $ do
            parseStatement "select name from users where age > 18"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Gt (Col "age") (LitInt 18)))
                    )

        it "tolerates extra whitespace" $ do
            parseStatement "SELECT   name   FROM   users"
                `shouldBe` Right (makeSelect ["name"] "users" Nothing)

        it "uses standard SQL escaping: '' is one quote" $ do
            parseStatement "SELECT name FROM users WHERE name = 'It''s ok'"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Eq (Col "name") (LitStr "It's ok")))
                    )

        it "treats a backslash as an ordinary character" $ do
            parseStatement "SELECT name FROM users WHERE name = 'a\\b'"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Eq (Col "name") (LitStr "a\\b")))
                    )

        it "parses an empty string literal" $ do
            parseStatement "SELECT name FROM users WHERE name = ''"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Eq (Col "name") (LitStr "")))
                    )

        it "parses a string that is a single quote" $ do
            parseStatement "SELECT name FROM users WHERE name = ''''"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Eq (Col "name") (LitStr "'")))
                    )

        it "rejects an unterminated string literal" $ do
            parseStatement "SELECT name FROM users WHERE name = 'oops"
                `shouldSatisfy` isLeft

        it "honours parentheses and AND/OR precedence" $ do
            parseStatement "SELECT name FROM users WHERE (age > 18 OR age < 5) AND name = 'Bob'"
                `shouldBe` Right
                    ( makeSelect
                        ["name"]
                        "users"
                        ( Just
                            ( And
                                ( Or
                                    (Gt (Col "age") (LitInt 18))
                                    (Lt (Col "age") (LitInt 5))
                                )
                                (Eq (Col "name") (LitStr "Bob"))
                            )
                        )
                    )

        it "rejects trailing junk after a complete query" $ do
            parseStatement "SELECT name FROM users extra junk"
                `shouldSatisfy` isLeft

        it "returns Left on missing table name" $ do
            parseStatement "SELECT name FROM"
                `shouldSatisfy` isLeft

        it "parses CREATE TABLE with two columns" $ do
            parseStatement "CREATE TABLE users (id INT, name TEXT)"
                `shouldBe` Right (CreateTable "users" [("id", TInt), ("name", TStr)])

        it "parses CREATE TABLE with BOOL column" $ do
            parseStatement "CREATE TABLE t (flag BOOL)"
                `shouldBe` Right (CreateTable "t" [("flag", TBool)])

        it "parses TRUE / FALSE as boolean literals (case-insensitive)" $ do
            parseStatement "INSERT INTO t (flag) VALUES (TRUE)"
                `shouldBe` Right (Insert "t" ["flag"] [[LitBool True]])
            parseStatement "INSERT INTO t (flag) VALUES (false)"
                `shouldBe` Right (Insert "t" ["flag"] [[LitBool False]])

        it "boolean literals work in WHERE (and don't need a column named true)" $ do
            parseStatement "SELECT * FROM t WHERE flag = TRUE"
                `shouldBe` Right (makeSelect ["*"] "t" (Just (Eq (Col "flag") (LitBool True))))

        it "inserts and reads back a boolean column end-to-end" $ do
            let db = [("t", Table "t" [("id", TInt), ("flag", TBool)] [] Nothing Nothing Nothing)]
            case runStatement db (Insert "t" ["id", "flag"] [[LitInt 1, LitBool True]]) of
                Left e -> expectationFailure e
                Right (db', _) ->
                    rowsOf (runStatement db' (makeSelect ["flag"] "t" Nothing))
                        `shouldBe` Right [[("flag", VBool True)]]

        it "parses CREATE TABLE with VARCHAR as TStr" $ do
            parseStatement "CREATE TABLE t (name VARCHAR)"
                `shouldBe` Right (CreateTable "t" [("name", TStr)])

        it "rejects CREATE TABLE with missing type" $ do
            parseStatement "CREATE TABLE t (id)"
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (事务)" $ do
        it "parses transaction control statements" $ do
            parseStatement "BEGIN" `shouldBe` Right BeginTransaction
            parseStatement "BEGIN ISOLATION LEVEL SERIALIZABLE" `shouldBe` Right BeginSerializableTransaction
            parseStatement "START TRANSACTION ISOLATION LEVEL SERIALIZABLE" `shouldBe` Right BeginSerializableTransaction
            parseStatement "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE" `shouldBe` Right BeginSerializableTransaction
            parseStatement "BEGIN ISOLATION LEVEL READ COMMITTED" `shouldSatisfy` isLeft
            parseStatement "BEGIN TRANSACTION" `shouldBe` Right BeginTransaction
            parseStatement "START TRANSACTION" `shouldBe` Right BeginTransaction
            parseStatement "begin transaction" `shouldBe` Right BeginTransaction
            parseStatement "COMMIT" `shouldBe` Right CommitTransaction
            parseStatement "COMMIT TRANSACTION" `shouldBe` Right CommitTransaction
            parseStatement "ROLLBACK" `shouldBe` Right RollbackTransaction
            parseStatement "rollback transaction" `shouldBe` Right RollbackTransaction
            parseStatement "SAVEPOINT spot" `shouldBe` Right (Savepoint "spot")
            parseStatement "savepoint spot" `shouldBe` Right (Savepoint "spot")
            parseStatement "ROLLBACK TO spot" `shouldBe` Right (RollbackToSavepoint "spot")
            parseStatement "ROLLBACK TO SAVEPOINT spot" `shouldBe` Right (RollbackToSavepoint "spot")
            parseStatement "RELEASE spot" `shouldBe` Right (ReleaseSavepoint "spot")
            parseStatement "RELEASE SAVEPOINT spot" `shouldBe` Right (ReleaseSavepoint "spot")

        it "requires a name on savepoint statements" $ do
            parseStatement "SAVEPOINT" `shouldSatisfy` isLeft
            parseStatement "ROLLBACK TO" `shouldSatisfy` isLeft
            parseStatement "RELEASE" `shouldSatisfy` isLeft

        it "parses the bare words only as whole words" $ do
            parseStatement "BEGINNER" `shouldSatisfy` isLeft
            parseStatement "COMMITTED" `shouldSatisfy` isLeft

        it "reports transaction control as session work" $ do
            mapM_
                ( \sql ->
                    (runStatement [("users", users)] =<< parseStatement sql)
                        `shouldSatisfy` either (isInfixOf "executed by the session") (const False)
                )
                ["BEGIN", "COMMIT", "ROLLBACK", "SAVEPOINT spot", "ROLLBACK TO spot", "RELEASE spot"]

        it "puts transaction errors under the protocol category" $ do
            errorCode "BEGIN is executed by the session" `shouldBe` "query_error"
            errorCategory "BEGIN is executed by the session" `shouldBe` ProtocolError

    describe "ChuSQL.Core.Engine.Syntax.Parser (JOIN)" $ do
        it "parses a simple JOIN without aliases" $ do
            parseStatement "SELECT name FROM users JOIN orders ON id = user_id"
                `shouldBe` Right
                    ( Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom =
                            FromJoin
                                InnerJoin
                                (FromTable Nothing "users")
                                (FromTable Nothing "orders")
                                (Eq (Col "id") (Col "user_id"))
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Nothing
                        }
                    )

        it "parses JOIN with aliases" $ do
            parseStatement "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id"
                `shouldBe` Right
                    ( Select
                        { selectItems = [("u.name", Col "u.name")]
                        , selectFrom =
                            FromJoin
                                InnerJoin
                                (FromTable (Just "u") "users")
                                (FromTable (Just "o") "orders")
                                (Eq (Col "u.id") (Col "o.user_id"))
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Nothing
                        }
                    )

        it "parses LEFT JOIN" $ do
            parseStatement "SELECT u.name FROM users u LEFT JOIN orders o ON u.id = o.user_id"
                `shouldBe` Right
                    ( Select
                        { selectItems = [("u.name", Col "u.name")]
                        , selectFrom =
                            FromJoin
                                LeftJoin
                                (FromTable (Just "u") "users")
                                (FromTable (Just "o") "orders")
                                (Eq (Col "u.id") (Col "o.user_id"))
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Nothing
                        }
                    )

        it "parses LEFT OUTER JOIN the same as LEFT JOIN" $ do
            fmap selectFrom (parseStatement "SELECT u.name FROM users u LEFT OUTER JOIN orders o ON u.id = o.user_id")
                `shouldBe` Right
                    ( FromJoin
                        LeftJoin
                        (FromTable (Just "u") "users")
                        (FromTable (Just "o") "orders")
                        (Eq (Col "u.id") (Col "o.user_id"))
                    )

    describe "ChuSQL.Core.Engine (USER)" $ do
        it "parses CREATE USER / ALTER USER / DROP USER case-insensitively" $ do
            parseStatement "CREATE USER alice IDENTIFIED BY 's3cret'"
                `shouldBe` Right (CreateUser "alice" "s3cret")
            parseStatement "create user alice identified by 's3cret'"
                `shouldBe` Right (CreateUser "alice" "s3cret")
            parseStatement "ALTER USER alice IDENTIFIED BY 'next-one'"
                `shouldBe` Right (AlterUser "alice" "next-one")
            parseStatement "alter user alice identified by 'next-one'"
                `shouldBe` Right (AlterUser "alice" "next-one")
            parseStatement "DROP USER alice"
                `shouldBe` Right (DropUser "alice")

        it "accepts a quoted account name so dot and dash are usable" $ do
            parseStatement "CREATE USER 'a.b-c' IDENTIFIED BY 'p'"
                `shouldBe` Right (CreateUser "a.b-c" "p")
            parseStatement "DROP USER 'a.b-c'"
                `shouldBe` Right (DropUser "a.b-c")

        it "keeps a doubled quote inside the password" $ do
            parseStatement "CREATE USER alice IDENTIFIED BY 'it''s ok'"
                `shouldBe` Right (CreateUser "alice" "it's ok")

        it "an empty password or a missing clause is an error" $ do
            (parseStatement "CREATE USER alice IDENTIFIED BY ''" >>= prepare testDB)
                `shouldSatisfy` isLeft
            parseStatement "CREATE USER alice" `shouldSatisfy` isLeft
            parseStatement "CREATE USER" `shouldSatisfy` isLeft
            parseStatement "DROP USER" `shouldSatisfy` isLeft

        it "refuses to invent account rows in the query engine" $ do
            (parseStatement "CREATE USER alice IDENTIFIED BY 's3cret'" >>= runStatement testDB)
                `shouldSatisfy` isLeft
            (parseStatement "ALTER USER alice IDENTIFIED BY 'next'" >>= runStatement testDB)
                `shouldSatisfy` isLeft
            (parseStatement "DROP USER alice" >>= runStatement testDB)
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (ROLE)" $ do
        it "parses CREATE ROLE / DROP ROLE case-insensitively" $ do
            parseStatement "CREATE ROLE analyst" `shouldBe` Right (CreateRole "analyst")
            parseStatement "create role analyst" `shouldBe` Right (CreateRole "analyst")
            parseStatement "DROP ROLE analyst" `shouldBe` Right (DropRole "analyst")
            parseStatement "drop role 'a.b'" `shouldBe` Right (DropRole "a.b")

        it "parses privilege grants on one table, on another database's table or on everything" $ do
            parseStatement "GRANT SELECT ON users TO analyst"
                `shouldBe` Right (GrantPrivileges ["SELECT"] "users" "analyst" False)
            parseStatement "grant select, insert on users to analyst"
                `shouldBe` Right (GrantPrivileges ["SELECT", "INSERT"] "users" "analyst" False)
            parseStatement "GRANT ALL ON sales.orders TO analyst"
                `shouldBe` Right (GrantPrivileges ["ALL"] "sales.orders" "analyst" False)
            parseStatement "GRANT DELETE ON * TO analyst"
                `shouldBe` Right (GrantPrivileges ["DELETE"] "*" "analyst" False)

        it "parses WITH GRANT OPTION on a privilege grant" $ do
            parseStatement "GRANT SELECT ON users TO analyst WITH GRANT OPTION"
                `shouldBe` Right (GrantPrivileges ["SELECT"] "users" "analyst" True)
            parseStatement "grant select, insert on * to analyst with grant option"
                `shouldBe` Right (GrantPrivileges ["SELECT", "INSERT"] "*" "analyst" True)
            parseStatement "GRANT SELECT ON users TO analyst WITH"
                `shouldSatisfy` isLeft

        it "parses database scopes, explicit tables and qualified wildcards" $ do
            parseStatement "GRANT CONNECT, CREATE ON DATABASE sales TO analyst"
                `shouldBe` Right (GrantPrivileges ["CONNECT", "CREATE"] "database:sales" "analyst" False)
            parseStatement "REVOKE CONNECT ON DATABASE sales FROM PUBLIC"
                `shouldBe` Right (RevokePrivileges ["CONNECT"] "database:sales" "PUBLIC")
            parseStatement "GRANT SELECT ON TABLE sales.orders TO analyst"
                `shouldBe` Right (GrantPrivileges ["SELECT"] "sales.orders" "analyst" False)
            parseStatement "REVOKE ALL ON sales.* FROM analyst"
                `shouldBe` Right (RevokePrivileges ["ALL"] "sales.*" "analyst")

        it "parses REVOKE symmetrically" $ do
            parseStatement "REVOKE SELECT ON users FROM analyst"
                `shouldBe` Right (RevokePrivileges ["SELECT"] "users" "analyst")
            parseStatement "revoke update, delete on * from analyst"
                `shouldBe` Right (RevokePrivileges ["UPDATE", "DELETE"] "*" "analyst")

        it "tells a role membership apart from a privilege grant" $ do
            parseStatement "GRANT analyst TO alice"
                `shouldBe` Right (GrantRole "analyst" ["alice"])
            parseStatement "grant analyst to alice, bob"
                `shouldBe` Right (GrantRole "analyst" ["alice", "bob"])
            parseStatement "REVOKE analyst FROM alice, bob"
                `shouldBe` Right (RevokeRole "analyst" ["alice", "bob"])

        it "an unknown privilege or a missing clause is an error" $ do
            parseStatement "GRANT EXECUTE ON users TO analyst" `shouldSatisfy` isLeft
            parseStatement "GRANT SELECT ON users" `shouldSatisfy` isLeft
            parseStatement "GRANT analyst TO" `shouldSatisfy` isLeft
            parseStatement "REVOKE analyst FROM" `shouldSatisfy` isLeft
            parseStatement "CREATE ROLE" `shouldSatisfy` isLeft
            parseStatement "DROP ROLE" `shouldSatisfy` isLeft

        it "checks role names, privileges and grant objects before execution" $ do
            (parseStatement "CREATE ROLE select" >>= prepare testDB) `shouldSatisfy` isLeft
            (parseStatement "DROP ROLE insert" >>= prepare testDB) `shouldSatisfy` isLeft
            (parseStatement "GRANT SELECT ON users TO analyst" >>= prepare testDB)
                `shouldBe` Right (GrantPrivileges ["SELECT"] "users" "analyst" False)
            (parseStatement "GRANT SELECT ON users TO analyst WITH GRANT OPTION" >>= prepare testDB)
                `shouldBe` Right (GrantPrivileges ["SELECT"] "users" "analyst" True)
            (parseStatement "GRANT SELECT ON users TO select" >>= prepare testDB) `shouldSatisfy` isLeft
            (parseStatement "REVOKE SELECT ON users FROM analyst" >>= prepare testDB)
                `shouldBe` Right (RevokePrivileges ["SELECT"] "users" "analyst")
            (parseStatement "GRANT analyst TO alice, bob" >>= prepare testDB)
                `shouldBe` Right (GrantRole "analyst" ["alice", "bob"])
            (parseStatement "REVOKE analyst FROM alice" >>= prepare testDB)
                `shouldBe` Right (RevokeRole "analyst" ["alice"])

        it "refuses to invent roles in the query engine (the server owns them)" $ do
            (parseStatement "CREATE ROLE analyst" >>= runStatement testDB) `shouldSatisfy` isLeft
            (parseStatement "DROP ROLE analyst" >>= runStatement testDB) `shouldSatisfy` isLeft
            (parseStatement "GRANT SELECT ON users TO analyst" >>= runStatement testDB) `shouldSatisfy` isLeft
            (parseStatement "REVOKE SELECT ON users FROM analyst" >>= runStatement testDB) `shouldSatisfy` isLeft
            (parseStatement "GRANT analyst TO alice" >>= runStatement testDB) `shouldSatisfy` isLeft
            (parseStatement "REVOKE analyst FROM alice" >>= runStatement testDB) `shouldSatisfy` isLeft

        it "user is reserved as an alias but still usable inside a longer name" $ do
            parseStatement "SELECT * FROM users user" `shouldSatisfy` isLeft
            parseStatement "SELECT user1 FROM users" `shouldBe` Right (Select [("user1", Col "user1")] (FromTable Nothing "users") Nothing [] Nothing [] Nothing)

    describe "ChuSQL.Core.Engine.Semantic" $ do
        it "matches GROUP BY references by identity without mixing self-join sources" $ do
            (parseStatement "SELECT id, COUNT(*) FROM users u GROUP BY u.id" >>= check testDB)
                `shouldBe` Right ()
            (parseStatement "SELECT o.id, COUNT(*) FROM users u JOIN orders o ON u.id = o.user_id GROUP BY u.id" >>= check testDB)
                `shouldSatisfy` either (isInfixOf "must appear in GROUP BY") (const False)

        it "rejects an unknown column in WHERE" $ do
            (parseStatement "SELECT name FROM users WHERE nope > 18" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in WHERE even when the table is empty" $ do
            (parseStatement "SELECT name FROM users WHERE nope > 18" >>= runStatement emptyDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in an ON condition" $ do
            (parseStatement "SELECT u.name FROM users u JOIN orders o ON u.nope = o.user_id" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a type mismatch inside a comparison" $ do
            (parseStatement "SELECT name FROM users WHERE name > 18" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a type mismatch even when the table is empty" $ do
            (parseStatement "SELECT name FROM users WHERE name > 18" >>= runStatement emptyDB)
                `shouldSatisfy` isLeft

        it "rejects a WHERE clause that is not a condition" $ do
            (parseStatement "SELECT name FROM users WHERE age" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a non-boolean WHERE even when the table is empty" $ do
            (parseStatement "SELECT name FROM users WHERE age" >>= runStatement emptyDB)
                `shouldSatisfy` isLeft

        it "rejects a value whose type does not match the column" $ do
            (parseStatement "INSERT INTO users (name, age) VALUES ('Dave', 'abc')" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in UPDATE SET" $ do
            (parseStatement "UPDATE users SET nope = 1" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in DELETE WHERE" $ do
            (parseStatement "DELETE FROM users WHERE nope > 1" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "still accepts a valid query" $ do
            rowsOf (parseStatement "SELECT name FROM users WHERE age > 18" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("name", VStr "Alice")]
                    , [("name", VStr "Carol")]
                    ]

        it "rejects an UPDATE whose value has the wrong type" $ do
            (parseStatement "UPDATE users SET age = 'abc'" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a type mismatch in an ON condition" $ do
            (parseStatement "SELECT u.name FROM users u JOIN orders o ON u.name = o.user_id" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in DELETE WHERE even when the table is empty" $ do
            (parseStatement "DELETE FROM users WHERE nope > 1" >>= runStatement emptyDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column in UPDATE SET even when the table is empty" $ do
            (parseStatement "UPDATE users SET nope = 1" >>= runStatement emptyDB)
                `shouldSatisfy` isLeft

        it "currently allows an INSERT that leaves a column out (known gap)" $ do
            (parseStatement "INSERT INTO users (name) VALUES ('Eve')" >>= runStatement testDB)
                `shouldSatisfy` isRight

        it "says which clause is wrong and which columns are available" $ do
            case parseStatement "SELECT name FROM users WHERE nope > 18" >>= runStatement testDB of
                Right _ -> expectationFailure "expected a Left"
                Left err -> do
                    err `shouldContain` "unknown column in WHERE"
                    err `shouldContain` "available: id, name, age"

        it "names INSERT when a target column does not exist" $ do
            case parseStatement "INSERT INTO users (nickname) VALUES (1)" >>= runStatement testDB of
                Right _ -> expectationFailure "expected a Left"
                Left err -> err `shouldContain` "unknown column in INSERT"

        it "names ORDER BY when a sort key does not exist" $ do
            case parseStatement "SELECT name FROM users ORDER BY nope" >>= runStatement testDB of
                Right _ -> expectationFailure "expected a Left"
                Left err -> err `shouldContain` "unknown column in ORDER BY"

        it "names ON and both types when a join condition mismatches" $ do
            case parseStatement "SELECT u.name FROM users u JOIN orders o ON u.name = o.user_id" >>= runStatement testDB of
                Right _ -> expectationFailure "expected a Left"
                Left err -> do
                    err `shouldContain` "ON: both sides of ="
                    err `shouldContain` "TStr and TInt"

        it "names the column and the expected type when an assignment has the wrong type" $ do
            case parseStatement "UPDATE users SET age = 'abc'" >>= runStatement testDB of
                Right _ -> expectationFailure "expected a Left"
                Left err -> err `shouldContain` "UPDATE: column age needs TInt, got TStr"

        it "accepts SELECT * across a join (the sentinel is not a column)" $ do
            (parseStatement "SELECT * FROM users u JOIN orders o ON u.id = o.user_id" >>= runStatement testDB)
                `shouldSatisfy` isRight

module DomainSpec (spec) where

import ChuSQL.Core.Engine (bindWrite, executeWriteM)
import ChuSQL.Core.Engine.Storage.IPC (closeConnection)
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (..))
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Data.Aeson.Types (parseEither)
import Data.Either (isLeft)
import Test.Hspec
import TestDatabase
import TestSession
import qualified ChuSQL.Core.Engine.Runtime.Query as Bound
import qualified ChuSQL.Core.Protocol as Wire

-- 持久化标量、枚举和领域类型。

-- | 运行持久化标量、枚举和领域类型测试
spec :: Spec
spec = do
    describe "persisted business scalars" $ do
        it "keeps canonical values, schema and indexed UUID equality after reopening" $ withTestSession $ \srv -> do
            withServerEnv srv $ do
                mapM_
                    (\source -> ipcSql source `shouldReturn` Right [])
                    [ "CREATE TABLE scalar_values (uid UUID PRIMARY KEY, created TIMESTAMPTZ, payload JSONB, ip INET)"
                    , "INSERT INTO scalar_values (uid, created, payload, ip) VALUES ('550E8400-E29B-41D4-A716-446655440000', '2026-01-01T00:00:00+08:00', '{\"b\":2,\"a\":1}', '2001:DB8::1')"
                    , "CREATE INDEX ON scalar_values (uid)"
                    ]
                ipcSql "UPDATE scalar_values SET created = '2026-02-29T00:00:00Z'" >>= (`shouldSatisfy` isLeft)
            closeConnection
            openSessionIn (dataDir srv)
            withServerEnv srv $
                ipcSql "SELECT created, payload, ip FROM scalar_values WHERE uid = '550E8400-E29B-41D4-A716-446655440000'"
                    `shouldReturn` Right [[("created", VStr "2025-12-31T16:00:00.000000Z"), ("payload", VStr "{\"a\":1,\"b\":2}"), ("ip", VStr "2001:0db8:0000:0000:0000:0000:0000:0001")]]

    describe "ChuSQL.Core.Engine (ENUM)" $ do
        it "parses named enum declarations and rejects invalid labels" $ do
            parseStatement "CREATE TYPE role AS ENUM ('reader', 'AUTHOR', '管理员')"
                `shouldBe` Right (CreateDomain "role" (DomainDefinition (plainColumn (CEnum "role" ["reader", "AUTHOR", "管理员"])) []))
            parseStatement "DROP TYPE role" `shouldBe` Right (DropDomain "role")
            mapM_
                (\sql -> parseStatement sql `shouldSatisfy` isLeft)
                ["CREATE TYPE role AS ENUM ()", "CREATE TYPE role AS ENUM ('a', 'a')", "CREATE TYPE role AS ENUM (1)", "CREATE TYPE role AS ENUM ('" ++ replicate 64 'x' ++ "')"]
            parseStatement ("CREATE TYPE role AS ENUM ('" ++ replicate 63 'x' ++ "')") `shouldSatisfy` either (const False) (const True)
            validEnumLabels [replicate 21 '界'] `shouldBe` True
            validEnumLabels [replicate 22 '界'] `shouldBe` False
            validEnumLabels ["a\0b"] `shouldBe` False
        it "round trips nominal enum schemas and encoded values" $ do
            let labels = ["", "AUTHOR", "管理员", "a,b)", "quote'", "domain(other,str)"]
                ty = CDomain "role" (CEnum "role" labels)
                value = VEnum "role" labels "管理员"
            parseColumnType (typeName ty) `shouldBe` Just ty
            parseColumnType "enum([])" `shouldBe` Nothing
            parseColumnType "enum([\"role\",[\"a\",\"a\"]])" `shouldBe` Nothing
            parseEither Wire.valueFromJSON (Wire.valueToJSON value) `shouldBe` Right value
            parseEither Wire.valueFromJSON (Wire.valueToJSON (VEnum "role" labels "unknown")) `shouldSatisfy` isLeft
        it "enforces labels on inserts updates and defaults" $ do
            let labels = ["reader", "author", "admin"]
                setup = ["CREATE TYPE role AS ENUM ('reader', 'author', 'admin')", "CREATE TABLE members (id INT, role role DEFAULT 'reader')", "INSERT INTO members (id) VALUES (1)", "INSERT INTO members (id, role) VALUES (2, 'admin'), (3, NULL)"]
            case domainSql [] setup of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    fmap snd (domainSql db ["SELECT role FROM members ORDER BY id"])
                        `shouldBe` Right [[("role", VEnum "role" labels "reader")], [("role", VEnum "role" labels "admin")], [("role", VNull)]]
                    mapM_
                        (\sql -> domainSql db [sql] `shouldSatisfy` isLeft)
                        ["INSERT INTO members (id, role) VALUES (4, 'Reader')", "INSERT INTO members (id, role) VALUES (4, 1)", "UPDATE members SET role = 'unknown' WHERE id = 1", "CREATE TABLE invalid (role role DEFAULT 'unknown')", "DROP TYPE role"]
                    fmap snd (domainSql db ["UPDATE members SET role = 'author' WHERE id = 1", "SELECT role FROM members WHERE id = 1"])
                        `shouldBe` Right [[("role", VEnum "role" labels "author")]]
                    domainSql db ["DROP TABLE members", "DROP TYPE role"] `shouldSatisfy` either (const False) (const True)
        it "validates existing text rows before conversion" $ do
            let setup = ["CREATE TYPE state AS ENUM ('a', 'b')", "CREATE TABLE items (id INT, value TEXT)", "INSERT INTO items (id, value) VALUES (1, 'a'), (2, 'unknown')"]
            case domainSql [] setup of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    domainSql db ["ALTER TABLE items ALTER COLUMN value TYPE state"] `shouldSatisfy` isLeft
                    domainSql db ["CREATE TYPE state AS ENUM ('c')"] `shouldSatisfy` isLeft
                    fmap snd (domainSql db ["DELETE FROM items WHERE id = 2", "ALTER TABLE items ALTER COLUMN value TYPE state", "SELECT value FROM items"])
                        `shouldBe` Right [[("value", VEnum "state" ["a", "b"] "a")]]
        it "orders compares and aggregates by declaration order" $ do
            let labels = ["z", "a", "b"]
                setup = ["CREATE TYPE status AS ENUM ('z', 'a', 'b')", "CREATE TABLE items (id INT, state status UNIQUE)", "INSERT INTO items (id, state) VALUES (1, 'z'), (2, 'a'), (3, 'b'), (4, NULL), (5, NULL)"]
                value = VEnum "status" labels
            fmap snd (domainSql [] (setup ++ ["SELECT state FROM items WHERE state > 'z' ORDER BY state"]))
                `shouldBe` Right [[("state", value "a")], [("state", value "b")]]
            fmap snd (domainSql [] (setup ++ ["SELECT MIN(state), MAX(state) FROM items"]))
                `shouldBe` Right [[("MIN(state)", value "z"), ("MAX(state)", value "b")]]
            domainSql [] (setup ++ ["INSERT INTO items (id, state) VALUES (6, 'a')"]) `shouldSatisfy` isLeft
            fmap snd (domainSql [] (setup ++ ["SELECT state, COUNT(*) FROM items WHERE state = 'z' GROUP BY state"]))
                `shouldBe` Right [[("state", value "z"), ("COUNT(*)", VInt 1)]]
        it "rejects different enum identities and implicit text column comparisons" $ do
            let setup = ["CREATE TYPE first AS ENUM ('a', 'b')", "CREATE TYPE second AS ENUM ('a', 'b')", "CREATE TABLE items (a first, b second, text_value TEXT)"]
            mapM_
                (\query -> domainSql [] (setup ++ [query]) `shouldSatisfy` isLeft)
                ["SELECT * FROM items WHERE a = b", "SELECT * FROM items WHERE a = text_value", "UPDATE items SET a = b", "UPDATE items SET a = text_value", "SELECT * FROM items WHERE a = 'unknown'"]
        it "keeps enum identity through IN and quantified subqueries" $ do
            let setup = ["CREATE TYPE state AS ENUM ('z', 'a', 'b')", "CREATE TABLE items (id INT, value state)", "INSERT INTO items (id, value) VALUES (1, 'z'), (2, 'a'), (3, 'b')"]
                expected = Right [[("id", VInt 2)], [("id", VInt 3)]]
            mapM_
                (\query -> fmap snd (domainSql [] (setup ++ [query])) `shouldBe` expected)
                ["SELECT id FROM items WHERE value IN ('a', 'b') ORDER BY id", "SELECT id FROM items WHERE value IN (SELECT value FROM items WHERE id > 1) ORDER BY id", "SELECT id FROM items WHERE value > ANY (SELECT value FROM items WHERE id = 1) ORDER BY id"]
            fmap snd (domainSql [] (setup ++ ["SELECT id FROM items WHERE 'a' IN (SELECT value FROM items) ORDER BY id LIMIT 1"])) `shouldBe` Right [[("id", VInt 1)]]
        it "preserves native boolean expressions" $ do
            fmap snd (domainSql [] ["CREATE TABLE flags (active BOOL)", "INSERT INTO flags (active) VALUES (TRUE), (FALSE)", "SELECT not(active) AS inactive FROM flags WHERE active"])
                `shouldBe` Right [[("inactive", VBool False)]]

    describe "ChuSQL.Core.Engine (DOMAIN)" $ do
        it "parses domain commands and named columns" $ do
            parseStatement "CREATE DOMAIN amount AS DECIMAL(12,2)" `shouldBe` Right (CreateDomain "amount" (DomainDefinition (plainColumn (CDecimal 12 2)) []))
            parseStatement "DROP DOMAIN amount" `shouldBe` Right (DropDomain "amount")
            parseStatement "SHOW DOMAINS" `shouldBe` Right ShowDomains
            parseStatement "CREATE TABLE items (price amount)" `shouldBe` Right (CreateTable "items" [("price", plainColumn (CDomain "amount" CStr))])
        it "inherits defaults and non-null across nested domains without freezing column declarations" $ do
            let setup =
                    [ "CREATE DOMAIN positive AS INT DEFAULT 3 NOT NULL CHECK (VALUE > 0)"
                    , "CREATE DOMAIN small AS positive DEFAULT 4 CHECK (VALUE < 10)"
                    , "CREATE TABLE items (id INT, qty small, own small DEFAULT 6)"
                    , "INSERT INTO items (id) VALUES (1)"
                    , "ALTER DOMAIN small SET DEFAULT 5"
                    , "INSERT INTO items (id) VALUES (2)"
                    , "ALTER DOMAIN small DROP DEFAULT"
                    , "INSERT INTO items (id) VALUES (3)"
                    ]
            fmap snd (domainSql [] (setup ++ ["SELECT qty, own FROM items ORDER BY id"]))
                `shouldBe` Right [[("qty", VInt 4), ("own", VInt 6)], [("qty", VInt 5), ("own", VInt 6)], [("qty", VInt 3), ("own", VInt 6)]]
            case domainSql [] setup of
                Left err -> expectationFailure err
                Right (db, _) ->
                    mapM_
                        (\sql -> domainSql db [sql] `shouldSatisfy` isLeft)
                        [ "INSERT INTO items (qty) VALUES (NULL)"
                        , "INSERT INTO items (qty) VALUES (0)"
                        , "INSERT INTO items (qty) VALUES (10)"
                        , "UPDATE items SET qty = 0"
                        ]
        it "accepts UNKNOWN in domain checks and checks explicit null separately from defaults" $ do
            fmap
                snd
                ( domainSql
                    []
                    [ "CREATE DOMAIN positive AS INT DEFAULT 2 CHECK (VALUE > 0)"
                    , "CREATE TABLE items (qty positive)"
                    , "INSERT INTO items (qty) VALUES (NULL)"
                    , "ALTER DOMAIN positive SET NOT NULL"
                    ]
                )
                `shouldSatisfy` isLeft
            fmap
                snd
                ( domainSql
                    []
                    [ "CREATE DOMAIN positive AS INT DEFAULT 2 CHECK (VALUE > 0)"
                    , "CREATE TABLE items (qty positive)"
                    , "INSERT INTO items (qty) VALUES (NULL)"
                    , "SELECT qty FROM items"
                    ]
                )
                `shouldBe` Right [[("qty", VNull)]]
            fmap
                snd
                ( domainSql
                    []
                    [ "CREATE DOMAIN positive AS INT NOT NULL"
                    , "ALTER DOMAIN positive DROP NOT NULL"
                    , "CREATE TABLE items (qty positive)"
                    , "INSERT INTO items (qty) VALUES (NULL)"
                    , "SELECT qty FROM items"
                    ]
                )
                `shouldBe` Right [[("qty", VNull)]]
        it "validates definitions even for unused domains and empty tables" $ do
            mapM_
                (\statements -> domainSql [] statements `shouldSatisfy` isLeft)
                [ ["CREATE DOMAIN bad AS INT DEFAULT 0 CHECK (VALUE > 0)"]
                , ["CREATE DOMAIN bad AS INT DEFAULT NULL NOT NULL"]
                , ["CREATE DOMAIN bad AS INT CHECK (missing > 0)"]
                , ["CREATE DOMAIN bad AS INT CHECK (VALUE + 1)"]
                , ["CREATE DOMAIN bad AS INT CHECK (COUNT(*) > 0)"]
                , ["CREATE DOMAIN bad AS INT CHECK (VALUE > (SELECT 1))"]
                , ["CREATE DOMAIN bad AS INT CHECK (unknown_fn(VALUE))"]
                , ["CREATE DOMAIN bad AS INT CONSTRAINT same CHECK (VALUE > 0) CONSTRAINT SAME CHECK (VALUE < 9)"]
                , ["CREATE DOMAIN positive AS INT CHECK (VALUE > 0)", "CREATE TABLE items (qty positive DEFAULT 0)"]
                , ["CREATE DOMAIN positive AS INT CHECK (VALUE > 0)", "CREATE DOMAIN child AS positive DEFAULT 0"]
                ]
        it "fills added columns from inherited defaults and validates retyped values" $ do
            let setup =
                    [ "CREATE DOMAIN positive AS INT DEFAULT 7 NOT NULL CHECK (VALUE > 0)"
                    , "CREATE TABLE items (id INT)"
                    , "INSERT INTO items (id) VALUES (1)"
                    , "ALTER TABLE items ADD COLUMN qty positive"
                    ]
            fmap snd (domainSql [] (setup ++ ["SELECT qty FROM items"])) `shouldBe` Right [[("qty", VInt 7)]]
            domainSql
                []
                [ "CREATE DOMAIN positive AS INT CHECK (VALUE > 0)"
                , "CREATE TABLE items (id INT)"
                , "INSERT INTO items (id) VALUES (0)"
                , "ALTER TABLE items ALTER COLUMN id TYPE positive"
                ]
                `shouldSatisfy` isLeft
        it "checks existing rows, dependent defaults and all nested constraints before publication" $ do
            let setup =
                    [ "CREATE DOMAIN base AS INT"
                    , "CREATE DOMAIN child AS base DEFAULT 8"
                    , "CREATE TABLE items (id INT, qty child)"
                    , "INSERT INTO items (id, qty) VALUES (1, 4)"
                    ]
            case domainSql [] setup of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    mapM_
                        (\sql -> domainSql db [sql] `shouldSatisfy` isLeft)
                        [ "ALTER DOMAIN base ADD CONSTRAINT large CHECK (VALUE > 5)"
                        , "ALTER DOMAIN base ADD CHECK (VALUE < 7)"
                        ]
                    fmap
                        snd
                        ( domainSql
                            db
                            [ "ALTER DOMAIN base ADD CONSTRAINT positive CHECK (VALUE > 0)"
                            , "ALTER DOMAIN child SET DEFAULT 0"
                            ]
                        )
                        `shouldSatisfy` isLeft
                    fmap snd (domainSql db ["SELECT qty FROM items"]) `shouldBe` Right [[("qty", VInt 4)]]
        it "preserves named constraints, drops one at a time and invalidates bound plans" $ do
            case domainSql
                []
                [ "CREATE DOMAIN qty AS INT CONSTRAINT positive CHECK (VALUE > 0) CHECK (VALUE < 10)"
                , "CREATE TABLE items (qty qty)"
                , "INSERT INTO items (qty) VALUES (4)"
                ] of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    Right statement <- pure (parseStatement "INSERT INTO items (qty) VALUES (5)")
                    Right bound <- pure (bindWrite db statement)
                    Right query <- pure (parseStatement "SELECT qty FROM items")
                    Right boundQuery <- pure (Bound.bindQuery db query)
                    Right (changed, _) <- pure (domainSql db ["ALTER DOMAIN qty DROP CONSTRAINT positive"])
                    runMemoryStorage (executeWriteM bound) changed `shouldSatisfy` either (const False) (isLeft . fst)
                    runMemoryStorage (Bound.executeQueryM boundQuery) changed `shouldSatisfy` either (const False) (isLeft . fst)
                    domainSql changed ["INSERT INTO items (qty) VALUES (0)"] `shouldSatisfy` either (const False) (const True)
                    domainSql changed ["INSERT INTO items (qty) VALUES (10)"] `shouldSatisfy` isLeft
                    domainSql changed ["ALTER DOMAIN qty DROP CONSTRAINT missing"] `shouldSatisfy` isLeft
                    fmap
                        snd
                        ( domainSql
                            changed
                            [ "ALTER DOMAIN qty DROP CONSTRAINT domain_check_1"
                            , "INSERT INTO items (qty) VALUES (10)"
                            , "SELECT qty FROM items"
                            ]
                        )
                        `shouldBe` Right [[("qty", VInt 4)], [("qty", VInt 10)]]
        it "parses signed numeric defaults without changing their signs" $ do
            fmap
                snd
                ( domainSql
                    []
                    [ "CREATE DOMAIN plus AS DOUBLE DEFAULT 1.25"
                    , "CREATE DOMAIN minus AS DOUBLE DEFAULT -1.25"
                    , "CREATE TABLE items (id INT, a plus, b minus)"
                    , "INSERT INTO items (id) VALUES (-2)"
                    , "SELECT id, a, b FROM items"
                    ]
                )
                `shouldBe` Right [[("id", VInt (-2)), ("a", VFloat 1.25), ("b", VFloat (-1.25))]]
        it "keeps a named type while applying its base semantics" $ do
            let result = domainSql [] ["CREATE DOMAIN label AS VARCHAR(3)", "CREATE TABLE items (name label)", "INSERT INTO items (name) VALUES ('abc')"]
            case result of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    fmap columnType (lookup "items" db >>= lookup "name" . tableCols) `shouldBe` Just (CDomain "label" (CVarchar 3))
                    fmap snd (domainSql db ["SELECT name FROM items"]) `shouldBe` Right [[("name", VStr "abc")]]
                    domainSql db ["INSERT INTO items (name) VALUES ('long')"] `shouldSatisfy` isLeft
        it "rejects unknown, duplicate and built-in domains" $ do
            mapM_
                (\sql -> domainSql [] sql `shouldSatisfy` isLeft)
                [ ["CREATE TABLE items (name missing)"]
                , ["CREATE DOMAIN INT AS INT"]
                , ["CREATE DOMAIN a AS INT", "CREATE DOMAIN A AS INT"]
                , ["CREATE DOMAIN a AS missing"]
                , ["CREATE DOMAIN bad AS VARCHAR(0)"]
                ]
        it "resolves nested domains and preserves their names and base checks" $ do
            let result = domainSql [] ["CREATE DOMAIN label AS VARCHAR(3)", "CREATE DOMAIN product_label AS label", "CREATE DOMAIN title AS product_label", "CREATE TABLE items (name title)", "INSERT INTO items (name) VALUES ('abc')"]
            case result of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    fmap columnType (lookup "items" db >>= lookup "name" . tableCols) `shouldBe` Just (CDomain "title" (CDomain "product_label" (CDomain "label" (CVarchar 3))))
                    fmap snd (domainSql db ["SELECT name FROM items"]) `shouldBe` Right [[("name", VStr "abc")]]
                    domainSql db ["INSERT INTO items (name) VALUES ('long')"] `shouldSatisfy` isLeft
                    domainSql db ["DROP DOMAIN label"] `shouldSatisfy` isLeft
        it "protects domain dependencies even without user columns" $ do
            domainSql [] ["CREATE DOMAIN a AS INT", "CREATE DOMAIN b AS a", "DROP DOMAIN a"] `shouldSatisfy` isLeft
            fmap snd (domainSql [] ["CREATE DOMAIN a AS INT", "CREATE DOMAIN b AS a", "DROP DOMAIN b", "DROP DOMAIN a", "SHOW DOMAINS"]) `shouldBe` Right []
            domainSql [] ["CREATE DOMAIN self AS self"] `shouldSatisfy` isLeft
        it "uses nested domains in column additions and conversions" $ do
            fmap snd (domainSql [] ["CREATE DOMAIN a AS INT", "CREATE DOMAIN b AS a", "CREATE TABLE items (id INT)", "INSERT INTO items (id) VALUES (2)", "ALTER TABLE items ADD COLUMN qty b", "ALTER TABLE items ALTER COLUMN id TYPE b", "SELECT id + 1 AS next, qty FROM items"]) `shouldBe` Right [[("next", VInt 3), ("qty", VNull)]]
        it "rejects cyclic catalog definitions without recursing forever" $ do
            case domainSql [] ["CREATE DOMAIN a AS INT", "CREATE DOMAIN b AS a"] of
                Left err -> expectationFailure err
                Right (db, _) -> do
                    let cyclic = map (\(name, table) -> if name == domainTableName "a" then (name, table{tableCols = [("base", plainColumn (CDomain "b" CStr))]}) else (name, table)) db
                    fmap snd (domainSql cyclic ["CREATE TABLE items (id b)"]) `shouldBe` Left "cyclic domain definition: b"
        it "prevents dropping a domain until its columns are removed" $ do
            domainSql [] ["CREATE DOMAIN code AS INT", "CREATE TABLE items (code code)", "DROP DOMAIN code"] `shouldSatisfy` isLeft
            fmap snd (domainSql [] ["CREATE DOMAIN code AS INT", "CREATE TABLE items (code code)", "DROP TABLE items", "DROP DOMAIN code", "SHOW DOMAINS"]) `shouldBe` Right []
            domainSql [] ["DROP DOMAIN missing"] `shouldSatisfy` isLeft
        it "resolves domains in ADD COLUMN and ALTER COLUMN TYPE" $ do
            fmap snd (domainSql [] ["CREATE DOMAIN code AS INT", "CREATE TABLE items (id INT)", "INSERT INTO items (id) VALUES (1)", "ALTER TABLE items ADD COLUMN code code", "ALTER TABLE items ALTER COLUMN id TYPE code", "SELECT id, code FROM items"]) `shouldBe` Right [[("id", VInt 1), ("code", VNull)]]
        it "hides and protects the domain catalog from SQL" $ do
            domainSql [] ["CREATE DOMAIN code AS INT", "SELECT * FROM __system_domain_code"] `shouldSatisfy` isLeft
            domainSql [] ["CREATE DOMAIN code AS INT", "DROP TABLE __system_domain_code"] `shouldSatisfy` isLeft
            domainSql [] ["CREATE TABLE __system_domain_fake (base INT)"] `shouldSatisfy` isLeft
        it "round trips named types and compares using the base type" $ do
            let ty = CDomain "amount" (CDecimal 12 2)
            parseColumnType (typeName ty) `shouldBe` Just ty
            comparableTypes ty CInt `shouldBe` True
            integerType (CDomain "code" CInt) `shouldBe` True
            coerceValue (CDomain "code" CInt) (VStr "bad") `shouldSatisfy` isLeft
        it "uses numeric domain columns in expressions and sorting" $ do
            fmap snd (domainSql [] ["CREATE DOMAIN quantity AS INT", "CREATE TABLE items (qty quantity)", "INSERT INTO items (qty) VALUES (2), (1)", "SELECT qty + 1 AS next FROM items ORDER BY qty"]) `shouldBe` Right [[("next", VInt 2)], [("next", VInt 3)]]
        it "uses boolean domains as conditions and logical operands" $ do
            fmap snd (domainSql [] ["CREATE DOMAIN flag AS BOOL", "CREATE TABLE items (active flag)", "INSERT INTO items (active) VALUES (TRUE), (FALSE), (NULL)", "SELECT active FROM items WHERE active AND TRUE"]) `shouldBe` Right [[("active", VBool True)]]

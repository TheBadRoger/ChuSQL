module ValueSpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement)
import ChuSQL.Core.Engine.Algebra.Expr (evalExpr)
import ChuSQL.Core.Engine.Algebra.Sort (sortRows, sortRowsTopK)
import ChuSQL.Core.Engine.Builtin
import ChuSQL.Core.Engine.Error (ErrorCategory (..), accountErrorCode, errorCategory, errorCode)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Data.Either (isLeft)
import Data.Hashable (hash)
import Test.Hspec
import TestDatabase

-- 值语义、内置函数和错误分类。

-- | 运行值语义、内置函数和错误分类测试
spec :: Spec
spec = do
    describe "ChuSQL.Core.Model (值语义唯一权威)" $ do
        it "treats an integral float and an int as the same value" $ do
            valuesEqual (VInt 1) (VFloat 1.0) `shouldBe` True
            compareValue (VInt 1) (VFloat 1.0) `shouldBe` EQ
            hash (VInt 1) `shouldBe` hash (VFloat 1.0)
            hashValue (VInt 1) `shouldBe` hashValue (VFloat 1.0)
            hashValue (VDecimal 1.00) `shouldBe` hashValue (VInt 1)
            hashValue (VDecimal 0.125) `shouldBe` hashValue (VFloat 0.125)
            let a = VDecimal 9007199254740993.125
                b = VDecimal 9007199254740993.126
            compareValue a b `shouldBe` LT
            valuesEqual a b `shouldBe` False

        it "keeps null, text and boolean in their own buckets" $ do
            hash VNull `shouldNotBe` hash (VInt 0)
            hash (VInt 1) `shouldNotBe` hash (VStr "1")
            hash (VStr "a") `shouldNotBe` hash (VBool True)

        it "orders null below every value and compares across families" $ do
            compareValue VNull (VInt minBound) `shouldBe` LT
            compareValue (VInt maxBound) VNull `shouldBe` GT
            compareValue VNull VNull `shouldBe` EQ
            compareValue (VInt 1) (VStr "a") `shouldBe` LT
            compareValue (VStr "a") (VBool True) `shouldBe` LT
            compareValue (VBool True) VNull `shouldBe` GT

        it "propagates null through comparisons" $ do
            evalExpr (Eq (Col "v") LitNull) [("v", VInt 1)] `shouldBe` Right VNull
            evalExpr (Gt LitNull (LitInt 1)) [] `shouldBe` Right VNull

        it "uses one comparability rule and one canonical form" $ do
            comparableTypes CInt CFloat `shouldBe` True
            assignable CInt CFloat `shouldBe` True
            assignable CStr CInt `shouldBe` False
            comparableTypes CInt CStr `shouldBe` False
            comparableTypes CStr CDate `shouldBe` True
            canonicalValue (VFloat 3.0) `shouldBe` VInt 3
            canonicalValue (VFloat 3.5) `shouldBe` VFloat 3.5

    describe "比较语义统一（排序 / 聚合 / 哈希连接）" $ do
        -- vals：在给定库上跑 SQL 只取值
        let vals db input = fmap (map (map snd)) (parseStatement input >>= rowsOf . runStatement db)
            -- seed：建一张两列空表
            seed name = case parseStatement ("CREATE TABLE " ++ name ++ " (id int, v int)") >>= runStatement emptyDB of
                Left e -> error e
                Right (db, _) -> db
            -- ins：插入一行，失败直接判测试失败
            ins db input = case parseStatement input >>= runStatement db of
                Left e -> error e
                Right (db', _) -> db'
            rows3 =
                ins
                    (ins (ins (seed "m") "INSERT INTO m (id, v) VALUES (1, 2)") "INSERT INTO m (id, v) VALUES (2, 1)")
                    "INSERT INTO m (id, v) VALUES (3, 2)"
            withNull =
                ins
                    (ins (ins (seed "m2") "INSERT INTO m2 (id, v) VALUES (1, 2)") "INSERT INTO m2 (id) VALUES (2)")
                    "INSERT INTO m2 (id, v) VALUES (3, 1)"

        it "sorts with the same rule that aggregates use" $ do
            map (map snd) (sortRows [("v", Asc)] [[("v", VFloat 1.5)], [("v", VNull)], [("v", VInt 1)]])
                `shouldBe` [[VNull], [VInt 1], [VFloat 1.5]]
            vals rows3 "SELECT v FROM m ORDER BY v, id" `shouldBe` Right [[VInt 1], [VInt 2], [VInt 2]]
            vals rows3 "SELECT v FROM m ORDER BY v DESC, id" `shouldBe` Right [[VInt 2], [VInt 2], [VInt 1]]
            vals rows3 "SELECT MIN(v), MAX(v) FROM m" `shouldBe` Right [[VInt 1, VInt 2]]

        it "keeps the first k rows of the same stable order when limiting a sort" $ do
            let rows = [[("id", VInt n), ("v", VInt (n `mod` 4))] | n <- [1 .. 33]]
                ordering = [("v", Asc), ("id", Desc)]
                flat = [("v", Asc)]
                values = map (map snd)
            values (sortRowsTopK ordering 5 rows) `shouldBe` take 5 (values (sortRows ordering rows))
            values (sortRowsTopK flat 7 rows) `shouldBe` take 7 (values (sortRows flat rows))
            values (sortRowsTopK ordering 33 rows) `shouldBe` values (sortRows ordering rows)
            values (sortRowsTopK ordering 0 rows) `shouldBe` []
            vals rows3 "SELECT id FROM m ORDER BY v LIMIT 2" `shouldBe` Right [[VInt 2], [VInt 1]]

        it "sorts the catalog names that are unknown into one code" $ do
            errorCode "unknown database: d" `shouldBe` "not_found"
            errorCode "unknown role: r" `shouldBe` "not_found"
            errorCode "unknown account" `shouldBe` "not_found"

        it "puts null first when sorting and skips it in aggregates" $ do
            vals withNull "SELECT v FROM m2 ORDER BY v" `shouldBe` Right [[VNull], [VInt 1], [VInt 2]]
            vals withNull "SELECT MIN(v), MAX(v), SUM(v), COUNT(v), COUNT(*) FROM m2"
                `shouldBe` Right [[VInt 1, VInt 2, VInt 3, VInt 2, VInt 3]]

        it "uses 1 and 1.0 as one key in predicates and unique columns" $ do
            let one = ins (seed "f1") "INSERT INTO f1 (id, v) VALUES (1, 1)"
            vals one "SELECT id FROM f1 WHERE v = 1.0" `shouldBe` Right [[VInt 1]]
            vals one "SELECT id FROM f1 WHERE v = 1" `shouldBe` Right [[VInt 1]]
            let uniqueTable = case parseStatement "CREATE TABLE uq (id int, v int UNIQUE)" >>= runStatement emptyDB of
                    Left e -> error e
                    Right (db, _) -> db
                seeded = ins uniqueTable "INSERT INTO uq (id, v) VALUES (1, 1)"
            case parseStatement "INSERT INTO uq (id, v) VALUES (2, 1.0)" >>= runStatement seeded of
                Left err -> err `shouldBe` "UNIQUE: duplicate value in column v"
                Right _ -> expectationFailure "1.0 must clash with 1 on a unique column"

    describe "ChuSQL.Core.Engine.Builtin (解析与调用唯一入口)" $ do
        it "resolves aggregate names case-insensitively" $ do
            resolveBuiltin "COUNT" `shouldBe` Just BCount
            resolveBuiltin "Sum" `shouldBe` Just BSum
            resolveBuiltin "median" `shouldBe` Nothing
            map fst builtinNames `shouldBe` ["count", "sum", "avg", "min", "max"]

        it "invokes every aggregate from one place" $ do
            invokeBuiltin BCountAll 3 [] `shouldBe` Right (VInt 3)
            invokeBuiltin BCount 3 [VInt 1, VNull, VInt 2] `shouldBe` Right (VInt 2)
            invokeBuiltin BSum 0 [] `shouldBe` Right VNull
            invokeBuiltin BSum 3 [VInt 1, VNull, VInt 2] `shouldBe` Right (VInt 3)
            invokeBuiltin BAvg 2 [VInt 1, VInt 3] `shouldBe` Right (VFloat 2)
            invokeBuiltin BMin 2 [VNull, VInt 4] `shouldBe` Right (VInt 4)
            invokeBuiltin BMax 2 [VNull, VInt 4] `shouldBe` Right (VInt 4)

        it "maps names to syntax nodes in one table" $ do
            builtinOfExpr CountAll `shouldBe` Just BCountAll
            builtinNode BCount (Col "age") `shouldBe` CountOf (Col "age")
            builtinNode BAvg (Col "age") `shouldBe` AvgOf (Col "age")
            aggregateArg (SumOf (Col "age")) `shouldBe` Just (Col "age")
            aggregateArg CountAll `shouldBe` Nothing
            unsupportedAggregate `shouldBe` "only COUNT, SUM, AVG, MIN and MAX can be aggregated"

        it "exposes one operator table and one executor" $ do
            operatorSymbol <$> operatorOfExpr (Add (LitInt 1) (LitInt 2)) `shouldBe` Just "+"
            operatorSymbol <$> operatorOfExpr (And (LitBool True) (LitBool False)) `shouldBe` Just "AND"
            executeOperator OpAdd [VInt 1, VInt 2] `shouldBe` Right (VInt 3)
            executeOperator OpDiv [VInt 1, VInt 0] `shouldBe` Left "division by zero"
            executeOperator OpNeg [VFloat 2] `shouldBe` Right (VFloat (-2))
            executeOperator OpEq [VInt 1, VFloat 1.0] `shouldBe` Right (VBool True)
            executeOperator OpGt [VNull, VInt 1] `shouldBe` Right VNull
            executeOperator OpAnd [VBool True, VNull] `shouldBe` Right VNull
            executeOperator OpOr [VBool True, VNull] `shouldBe` Right (VBool True)
            executeOperator OpAdd [VInt 1] `shouldSatisfy` isLeft
            executeOperator OpNeg [VInt 1, VInt 2] `shouldSatisfy` isLeft

        it "keeps null comparisons three-valued" $ do
            inValues VNull [VInt 1] `shouldBe` Right VNull
            inValues (VInt 1) [VInt 1, VNull] `shouldBe` Right (VBool True)
            inValues (VInt 2) [VInt 1, VNull] `shouldBe` Right VNull
            threeValuedNot VNull `shouldBe` VNull
            threeValuedNot (VBool True) `shouldBe` VBool False

    describe "ChuSQL.Core.Engine.Error (错误分类唯一入口)" $ do
        it "maps messages to wire codes without changing them" $ do
            errorCode "no database selected" `shouldBe` "no_database"
            errorCode "administrator required" `shouldBe` "forbidden"
            errorCode "unknown table: t" `shouldBe` "not_found"
            errorCode "unknown column: c" `shouldBe` "query_error"
            errorCode "type error: expected two numbers" `shouldBe` "query_error"
            errorCode "something else" `shouldBe` "query_error"

        it "keeps the account service codes in the same module" $ do
            accountErrorCode "account already exists" `shouldBe` "conflict"
            accountErrorCode "unknown account" `shouldBe` "not_found"
            accountErrorCode "disk gone" `shouldBe` "storage_error"

        it "classifies the same messages into categories" $ do
            errorCategory "no database selected" `shouldBe` NoDatabaseError
            errorCategory "administrator required" `shouldBe` PermissionError
            errorCategory "unknown table: t" `shouldBe` CatalogError
            errorCategory "type error: expected two numbers" `shouldBe` TypeError
            errorCategory "storage library call failed: x" `shouldBe` StorageError
            errorCategory "unsupported protocol version" `shouldBe` ProtocolError
            errorCategory "something else" `shouldBe` UnknownError

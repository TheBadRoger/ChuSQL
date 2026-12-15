module JoinSpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement, runStatementM)
import ChuSQL.Core.Engine.Algebra.Eval (evalRelOp)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..), renderPlan)
import ChuSQL.Core.Engine.Algebra.Optimize (optimize)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Builtin
import ChuSQL.Core.Engine.Semantic (prepare)
import ChuSQL.Core.Engine.Storage (MonadStorage (..))
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (..))
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Data.Either (fromRight, isLeft)
import Data.List (isInfixOf)
import Test.Hspec
import TestDatabase
import TestSession
import qualified ChuSQL.Core.Engine.Runtime.Query as Bound

-- 连接、子查询和物化执行次数。

-- | 运行连接、子查询和物化执行次数测试
spec :: Spec
spec = do
    describe "ChuSQL.Core.Engine (JOIN)" $ do
        it "preserves duplicate key order, numeric equality and NULL padding in hash joins" $ do
            let leftRows = [[("id", key)] | key <- [VInt 1, VInt 2, VNull, VInt 3, VInt 1]]
                rightRows =
                    [ [("user_id", key), ("id", VInt position)]
                    | (position, key) <- zip [1 ..] [VInt 1, VInt 2, VFloat 1, VNull, VInt 2, VInt 1]
                    ]
                db = [("users", users{tableRows = leftRows, tableCols = [("id", TInt)]}), ("orders", orders{tableRows = rightRows, tableCols = [("user_id", TInt), ("id", TInt)]})]
                -- \| 派生右表直接覆盖哈希连接路径
                plan kind = Join kind (Scan (Just "u") "users" Nothing) (Derived Automatic (Just "o") (Scan Nothing "orders" Nothing)) (Eq (Col "u.id") (Col "o.user_id"))
                -- \| 构造预期输出行
                output key other position = [("u.id", key), ("o.user_id", other), ("o.id", position)]
                ones = [output (VInt 1) other (VInt position) | (other, position) <- [(VInt 1, 1), (VFloat 1, 3), (VInt 1, 6)]]
                twos = [output (VInt 2) (VInt 2) (VInt position) | position <- [2, 5]]
            evalRelOp db (plan InnerJoin) `shouldBe` Right (ones ++ twos ++ ones)
            evalRelOp db (plan LeftJoin)
                `shouldBe` Right (ones ++ twos ++ [output VNull VNull VNull, output (VInt 3) VNull VNull] ++ ones)

        it "executes a two-table JOIN with aliases" $ do
            rowsOf (parseStatement "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Pen")]
                    ]

        it "executes JOIN with WHERE" $ do
            rowsOf (parseStatement "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 20" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    ]

        it "executes JOIN with ORDER BY" $ do
            rowsOf (parseStatement "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id ORDER BY o.product DESC" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("u.name", VStr "Bob"), ("o.product", VStr "Pen")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    ]

        it "executes JOIN with LIMIT" $ do
            rowsOf (parseStatement "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id LIMIT 2" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    ]

        it "returns Left when JOIN table not found" $ do
            runStatement
                testDB
                ( Select
                    { selectItems = [("u.name", Col "u.name")]
                    , selectFrom =
                        FromJoin
                            InnerJoin
                            (FromTable (Just "u") "users")
                            (FromTable (Just "x") "nonexistent")
                            (Eq (Col "u.id") (Col "x.id"))
                    , selectWhere = Nothing
                    , selectGroupBy = []
                    , selectHaving = Nothing
                    , selectOrderBy = []
                    , selectLimit = Nothing
                    }
                )
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (LEFT JOIN)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB

        it "keeps unmatched left rows and fills the right side with NULL" $ do
            sql "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id"
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Pen")]
                    , [("u.name", VStr "Carol"), ("o.product", VNull)]
                    ]

        it "emits NULL rows even when the right table is empty" $ do
            let db = [("users", users), ("orders", orders{tableRows = []})]
            (parseStatement "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id" >>= rowsOf . runStatement db)
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VNull)]
                    , [("u.name", VStr "Bob"), ("o.product", VNull)]
                    , [("u.name", VStr "Carol"), ("o.product", VNull)]
                    ]

        it "a WHERE on the right side drops the NULL rows again" $ do
            sql "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE o.product IS NOT NULL"
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Pen")]
                    ]

        it "a WHERE on the left side keeps the NULL rows" $ do
            sql "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE u.age > 18"
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Carol"), ("o.product", VNull)]
                    ]

        it "matches INNER JOIN when every left row has a match" $ do
            sql "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE o.product IS NOT NULL ORDER BY o.product"
                `shouldBe` sql "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id ORDER BY o.product"

        it "keeps LEFT JOIN results identical after optimization" $ do
            sameResultAsUnoptimized "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id"
            sameResultAsUnoptimized "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE u.age > 18"

        it "keeps the LeftJoin node and does not push a right-side predicate across it" $ do
            fmap (leftJoinKinds . optimize testDB) (parseStatement "SELECT u.name FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE o.product = 'Book'" >>= translate)
                `shouldBe` Right [True]

        it "a non-equi ON goes through the nested loop path and still fills NULLs" $ do
            sql "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id > o.user_id"
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VNull)]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Pen")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Cup")]
                    ]

    describe "ChuSQL.Core.Engine (JOIN 嵌套循环)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB

        it "keeps columns from both sides when the ON has no equi key" $ do
            sql "SELECT u.name, o.product FROM users u JOIN orders o ON u.id > o.user_id"
                `shouldBe` Right
                    [ [("u.name", VStr "Bob"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Bob"), ("o.product", VStr "Cup")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Pen")]
                    , [("u.name", VStr "Carol"), ("o.product", VStr "Cup")]
                    ]

    describe "ChuSQL.Core.Engine (子查询)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB

        it "IN (subquery) keeps the rows whose value the subquery returns" $ do
            sql "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders)"
                `shouldBe` Right [[("name", VStr "Alice")], [("name", VStr "Bob")]]

        it "NOT IN (subquery) keeps the other rows" $ do
            sql "SELECT name FROM users WHERE id NOT IN (SELECT user_id FROM orders)"
                `shouldBe` Right [[("name", VStr "Carol")]]

        it "EXISTS works as a correlated subquery" $ do
            sql "SELECT u.name FROM users u WHERE EXISTS (SELECT * FROM orders o WHERE o.user_id = u.id)"
                `shouldBe` Right [[("u.name", VStr "Alice")], [("u.name", VStr "Bob")]]

        it "NOT EXISTS keeps the rows with no match" $ do
            sql "SELECT u.name FROM users u WHERE NOT EXISTS (SELECT * FROM orders o WHERE o.user_id = u.id)"
                `shouldBe` Right [[("u.name", VStr "Carol")]]

        it "a scalar subquery is compared as a single value" $ do
            sql "SELECT name FROM users WHERE age > (SELECT AVG(age) FROM users)"
                `shouldBe` Right [[("name", VStr "Alice")], [("name", VStr "Carol")]]

        it "a scalar subquery with no rows behaves like NULL" $ do
            sql "SELECT name FROM users WHERE age > (SELECT age FROM users WHERE id = 99)"
                `shouldBe` Right []

        it "rejects a scalar subquery that returns more than one row" $ do
            (parseStatement "SELECT name FROM users WHERE age > (SELECT age FROM users)" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a scalar subquery with more than one column" $ do
            (parseStatement "SELECT name FROM users WHERE age > (SELECT id, age FROM users)" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects an unknown column inside a subquery" $ do
            (parseStatement "SELECT name FROM users WHERE id IN (SELECT nope FROM orders)" >>= runStatement testDB)
                `shouldSatisfy` isLeft

        it "rejects a subquery that is not a SELECT" $ do
            runStatement testDB (Delete "users" (Just (ExistsSub (Subquery (DropTable "orders") []) False)))
                `shouldSatisfy` isLeft

        it "runs a subquery in a JOIN condition" $ do
            sql "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id AND o.product IN (SELECT product FROM orders WHERE user_id = 1)"
                `shouldBe` Right
                    [ [("u.name", VStr "Alice"), ("o.product", VStr "Book")]
                    , [("u.name", VStr "Alice"), ("o.product", VStr "Cup")]
                    ]

        it "keeps subquery results identical after optimization" $ do
            sameResultAsUnoptimized "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders)"
            sameResultAsUnoptimized "SELECT u.name FROM users u WHERE EXISTS (SELECT * FROM orders o WHERE o.user_id = u.id)"

    describe "ChuSQL.Core.Engine (子查询去相关)" $ do
        it "reuses an uncorrelated JOIN subquery across all pairs" $ do
            let query = "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id AND o.product IN (SELECT product FROM orders WHERE user_id = 1)"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Alice", VStr "Book"], [VStr "Alice", VStr "Cup"]]
            scanTimes "orders" scans `shouldBe` 2
            sameResultAsUnoptimized query

        it "reuses JOIN subqueries by values from both sides" $ do
            let query = "SELECT o.product FROM orders o JOIN users u ON o.user_id = u.id AND EXISTS (SELECT id FROM users x WHERE x.id = o.user_id AND x.age = u.age)"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Book"], [VStr "Pen"], [VStr "Cup"]]
            scanTimes "users" scans `shouldBe` 7
            sameResultAsUnoptimized query

        it "keeps unmatched LEFT JOIN rows with a cached subquery" $ do
            let query = "SELECT u.name, o.product FROM users u LEFT JOIN orders o ON u.id = o.user_id AND EXISTS (SELECT id FROM users WHERE id = 1)"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Alice", VStr "Book"], [VStr "Alice", VStr "Cup"], [VStr "Bob", VStr "Pen"], [VStr "Carol", VNull]]
            scanTimes "users" scans `shouldBe` 2
            sameResultAsUnoptimized query

        it "does not evaluate JOIN subqueries when there are no pairs" $ do
            let query = "SELECT u.name FROM users u LEFT JOIN (SELECT id FROM orders WHERE id < 0) o ON EXISTS (SELECT 1 / 0 FROM orders)"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]
            scanTimes "orders" scans `shouldBe` 1
            sameResultAsUnoptimized query

        it "propagates JOIN subquery errors before subsequent pairs" $ do
            fst (countedRun "SELECT u.name FROM users u JOIN orders o ON EXISTS (SELECT 1 / 0 FROM orders)")
                `shouldSatisfy` either (isInfixOf "division by zero") (const False)

        it "runs a non-correlated subquery only once" $ do
            let (result, scans) = countedRun "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders)"
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Alice"], [VStr "Bob"]]
            scanTimes "orders" scans `shouldBe` 1

        it "scans simple correlated equality once through a semi join" $ do
            let (result, scans) =
                    countedRun "SELECT o.product FROM orders o WHERE EXISTS (SELECT * FROM users u WHERE u.id = o.user_id)"
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Book"], [VStr "Pen"], [VStr "Cup"]]
            scanTimes "users" scans `shouldBe` 1
            scanTimes "orders" scans `shouldBe` 1

        it "runs a non-correlated subquery in a computed column only once" $ do
            let (result, scans) = countedRun "SELECT name, (SELECT COUNT(*) FROM orders) FROM users"
            length (fromRight [] result) `shouldBe` 3
            scanTimes "orders" scans `shouldBe` 1

    describe "semi joins" $ do
        let keysDB =
                [
                    ( "left_keys"
                    , users
                        { tableName = "left_keys"
                        , tableCols = [("k", TInt)]
                        , tableRows = [[("k", value)] | value <- [VInt 1, VInt 1, VInt 2, VNull, VInt 3]]
                        }
                    )
                ,
                    ( "right_keys"
                    , users
                        { tableName = "right_keys"
                        , tableCols = [("k", TInt)]
                        , tableRows = [[("k", value)] | value <- [VInt 1, VInt 1, VNull]]
                        }
                    )
                ]
            -- \| 在键边界数据上执行查询
            sql input = fmap (map (map snd)) (rowsOf (parseStatement input >>= runStatement keysDB))
            -- \| 检查经过语义解析的优化计划
            plan input = renderPlan . optimize testDB <$> (parseStatement input >>= prepare testDB >>= translate)

        it "keeps left duplicates without multiplying right matches" $ do
            sql "SELECT k FROM left_keys WHERE k IN (SELECT k FROM right_keys)"
                `shouldBe` Right [[VInt 1], [VInt 1]]
            sql "SELECT l.k FROM left_keys l WHERE EXISTS (SELECT 1 FROM right_keys r WHERE r.k = l.k)"
                `shouldBe` Right [[VInt 1], [VInt 1]]

        it "distinguishes NOT EXISTS from NULL-aware NOT IN" $ do
            sql "SELECT l.k FROM left_keys l WHERE NOT EXISTS (SELECT 1 FROM right_keys r WHERE l.k = r.k)"
                `shouldBe` Right [[VInt 2], [VNull], [VInt 3]]
            sql "SELECT k FROM left_keys WHERE k NOT IN (SELECT k FROM right_keys)" `shouldBe` Right []
            sql "SELECT k FROM left_keys WHERE k NOT IN (SELECT k FROM right_keys WHERE k = 1)"
                `shouldBe` Right [[VInt 2], [VInt 3]]

        it "applies empty-set rules even to NULL left values" $ do
            sql "SELECT k FROM left_keys WHERE k IN (SELECT k FROM right_keys WHERE k < 0)" `shouldBe` Right []
            sql "SELECT k FROM left_keys WHERE k NOT IN (SELECT k FROM right_keys WHERE k < 0)"
                `shouldBe` Right [[VInt 1], [VInt 1], [VInt 2], [VNull], [VInt 3]]
            sql "SELECT l.k FROM left_keys l WHERE NOT EXISTS (SELECT r.k FROM right_keys r WHERE r.k = l.k AND r.k < 0)"
                `shouldBe` Right [[VInt 1], [VInt 1], [VInt 2], [VNull], [VInt 3]]

        it "plans eligible predicates as semi joins and scans the right once" $ do
            mapM_
                ( \query -> do
                    plan query `shouldSatisfy` either (const False) (isInfixOf "SemiJoin")
                    sameResultAsUnoptimized query
                )
                [ "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders)"
                , "SELECT name FROM users WHERE id NOT IN (SELECT user_id FROM orders)"
                , "SELECT o.product FROM orders o WHERE EXISTS (SELECT 1 FROM users u WHERE u.id = o.user_id)"
                , "SELECT o.product FROM orders o WHERE NOT EXISTS (SELECT 1 FROM users u WHERE o.user_id = u.id)"
                , "SELECT u.id FROM users u WHERE EXISTS (SELECT 1 FROM orders o WHERE o.user_id = u.id AND o.id > 1)"
                , "SELECT u.id FROM users u WHERE NOT EXISTS (SELECT 1 FROM orders o WHERE o.product = 'Book' AND u.id = o.user_id)"
                ]
            let (_, scans) = countedRun "SELECT o.product FROM orders o WHERE EXISTS (SELECT 1 FROM users u WHERE u.id = o.user_id)"
            scanTimes "users" scans `shouldBe` 1
            let (matched, filtered) = countedRun "SELECT u.id FROM users u WHERE EXISTS (SELECT 1 FROM orders o WHERE o.user_id = u.id AND o.id > 1)"
            fmap (map (map snd)) matched `shouldBe` Right [[VInt 1], [VInt 2]]
            scanTimes "orders" filtered `shouldBe` 1

        it "keeps complex correlation and risky left keys on the original path" $ do
            mapM_
                (\query -> plan query `shouldSatisfy` either (const False) (not . isInfixOf "SemiJoin"))
                [ "SELECT name FROM users WHERE 1 / (id - 1) IN (SELECT id FROM orders)"
                , "SELECT u.name FROM users u WHERE EXISTS (SELECT 1 / 0 FROM orders o WHERE o.user_id = u.id)"
                , "SELECT u.name FROM users u WHERE EXISTS (SELECT 1 FROM orders o WHERE o.user_id > u.id)"
                , "SELECT u.name FROM users u WHERE EXISTS (SELECT 1 FROM orders o WHERE o.user_id = u.id AND 1 / o.id > 0)"
                , "SELECT u.name FROM users u WHERE EXISTS (SELECT 1 FROM orders o WHERE o.user_id = u.id AND o.id > u.id)"
                , "SELECT u.name FROM users u WHERE EXISTS (SELECT COUNT(*) FROM orders o WHERE o.user_id = u.id)"
                ]
            sameResultAsUnoptimized "SELECT u.name FROM users u WHERE EXISTS (SELECT COUNT(*) FROM orders o WHERE o.user_id = u.id)"

        it "skips the right side for empty left input and preserves right errors" $ do
            let (empty, scans) = countedRun "SELECT d.id FROM (SELECT id FROM users WHERE id < 0) d WHERE d.id IN (SELECT 1 / 0 FROM orders)"
            empty `shouldBe` Right []
            scanTimes "orders" scans `shouldBe` 0
            fst (countedRun "SELECT id FROM users WHERE id IN (SELECT 1 / (id - 2) FROM orders)")
                `shouldBe` Left "division by zero"
            fst (countedRun "SELECT u.id FROM users u WHERE EXISTS (SELECT 1 / 0 FROM orders o WHERE o.user_id = u.id)")
                `shouldBe` Left "division by zero"

        it "retains mixed numeric comparison at the floating precision boundary" $ do
            let db =
                    [
                        ( "big"
                        , users
                            { tableName = "big"
                            , tableCols = [("id", TInt)]
                            , tableRows = [[("id", VInt value)] | value <- [9007199254740995, 9007199254740996, 9007199254740997, 9007199254740998]]
                            }
                        )
                    ,
                        ( "floats"
                        , users
                            { tableName = "floats"
                            , tableCols = [("value", plainColumn CFloat)]
                            , tableRows = [[("value", VFloat 9007199254740996)]]
                            }
                        )
                    ]
                result = do
                    statement <- parseStatement "SELECT id FROM big WHERE id IN (SELECT value FROM floats)"
                    original <- prepare db statement >>= translate
                    unoptimized <- evalRelOp db original
                    optimized <- rowsOf (runStatement db statement)
                    Right (unoptimized, optimized)
                expected = [[("id", VInt 9007199254740995)], [("id", VInt 9007199254740996)], [("id", VInt 9007199254740997)]]
            result `shouldBe` Right (expected, expected)

        it "keeps nested enclosing scopes and repeated bindings distinct" $ do
            sameResultAsUnoptimized "SELECT u.id FROM users u WHERE EXISTS (SELECT o.id FROM orders o WHERE EXISTS (SELECT x.id FROM users x WHERE x.id = u.id))"
            sameResultAsUnoptimized "SELECT u.id FROM users u WHERE EXISTS (SELECT o.id FROM orders o WHERE EXISTS (SELECT x.id FROM users x WHERE x.id = o.user_id))"

        it "shares independent IN results with other subquery consumers" $ do
            let (result, scans) = countedRun "SELECT name, (SELECT COUNT(*) FROM orders) AS n FROM users WHERE id IN (SELECT COUNT(*) FROM orders)"
            result `shouldBe` Right [[("name", VStr "Carol"), ("n", VInt 3)]]
            scanTimes "orders" scans `shouldBe` 1

        it "preserves grouping, DISTINCT, ordering and LIMIT around semi joins" $ do
            mapM_
                sameResultAsUnoptimized
                [ "SELECT DISTINCT user_id FROM orders WHERE user_id IN (SELECT id FROM users) ORDER BY user_id DESC LIMIT 1"
                , "SELECT user_id, COUNT(*) FROM orders WHERE user_id IN (SELECT id FROM users) GROUP BY user_id HAVING COUNT(*) > 1 ORDER BY COUNT(*) DESC"
                , "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders ORDER BY id LIMIT 1) ORDER BY age + 1"
                ]
            case parseStatement "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders)" >>= prepare testDB >>= translate of
                Left err -> expectationFailure err
                Right original -> optimize testDB (optimize testDB original) `shouldBe` optimize testDB original

        it "executes semi and anti joins with NULL through storage IPC" $
            withTestDatabase $ do
                mapM_
                    (\input -> ipcSql input `shouldReturn` Right [])
                    [ "CREATE TABLE semi_left (k int)"
                    , "CREATE TABLE semi_right (k int)"
                    , "INSERT INTO semi_left (k) VALUES (1), (1), (2), (NULL)"
                    , "INSERT INTO semi_right (k) VALUES (1), (1), (NULL)"
                    ]
                ipcSql "SELECT l.k FROM semi_left l WHERE EXISTS (SELECT 1 FROM semi_right r WHERE r.k = l.k)"
                    `shouldReturn` Right [[("l.k", VInt 1)], [("l.k", VInt 1)]]
                ipcSql "SELECT l.k FROM semi_left l WHERE NOT EXISTS (SELECT 1 FROM semi_right r WHERE r.k = l.k)"
                    `shouldReturn` Right [[("l.k", VInt 2)], [("l.k", VNull)]]
                ipcSql "SELECT k FROM semi_left WHERE k NOT IN (SELECT k FROM semi_right)" `shouldReturn` Right []
                ipcSql "SELECT k FROM semi_left WHERE k NOT IN (SELECT k FROM semi_right WHERE k < 0)"
                    `shouldReturn` Right [[("k", VInt 1)], [("k", VInt 1)], [("k", VInt 2)], [("k", VNull)]]

    describe "NULL membership in empty subqueries" $ do
        -- \| 在测试库运行并取值
        let values input = fmap (map (map snd)) (rowsOf (parseStatement input >>= runStatement testDB))
        it "uses the same empty-set rule for membership and quantified comparison" $ do
            inValues VNull [] `shouldBe` Right (VBool False)
            values "SELECT NULL IN (SELECT id FROM orders WHERE id < 0), NULL NOT IN (SELECT id FROM orders WHERE id < 0), NULL = ANY (SELECT id FROM orders WHERE id < 0), NULL <> ALL (SELECT id FROM orders WHERE id < 0)"
                `shouldBe` Right [[VBool False, VBool True, VBool False, VBool True]]
        it "retains unknown results for nonempty sets" $ do
            values "SELECT NULL IN (SELECT id FROM orders), NULL NOT IN (SELECT id FROM orders), NULL IN (NULL), NULL NOT IN (NULL)"
                `shouldBe` Right [[VNull, VNull, VNull, VNull]]
        it "keeps optimized filtering identical to the original plan" $ do
            mapM_
                sameResultAsUnoptimized
                [ "SELECT name FROM users WHERE NULL IN (SELECT id FROM orders WHERE id < 0)"
                , "SELECT name FROM users WHERE NULL NOT IN (SELECT id FROM orders WHERE id < 0)"
                ]

    describe "query materialization" $ do
        it "shares one subquery across predicates, ordering and output" $ do
            let query = "SELECT name, (SELECT COUNT(*) FROM orders) AS n FROM users WHERE (SELECT COUNT(*) FROM orders) > 0 ORDER BY (SELECT COUNT(*) FROM orders) + age DESC"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Carol", VInt 3], [VStr "Alice", VInt 3], [VStr "Bob", VInt 3]]
            scanTimes "orders" scans `shouldBe` 1
            sameResultAsUnoptimized query

        it "shares correlated results by referenced values across operators" $ do
            let query = "SELECT o.product, (SELECT COUNT(*) FROM users u WHERE u.id = o.user_id) AS n FROM orders o WHERE (SELECT COUNT(*) FROM users u WHERE u.id = o.user_id) > 0 ORDER BY o.product"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Book", VInt 1], [VStr "Cup", VInt 1], [VStr "Pen", VInt 1]]
            scanTimes "users" scans `shouldBe` 2
            sameResultAsUnoptimized query

        it "shares rows while preserving each subquery consumer's semantics" $ do
            let (result, scans) = countedRun "SELECT EXISTS (SELECT id FROM orders) AS found, 1 IN (SELECT id FROM orders) AS member, 0 < ALL (SELECT id FROM orders) AS positive"
            fmap (map (map snd)) result `shouldBe` Right [[VBool True, VBool True, VBool True]]
            scanTimes "orders" scans `shouldBe` 1
            fst (countedRun "SELECT EXISTS (SELECT id FROM orders), (SELECT id FROM orders)")
                `shouldBe` Left "scalar subquery returned more than one row"

        it "shares empty results without confusing NULL and existence" $ do
            let (result, scans) = countedRun "SELECT (SELECT id FROM orders WHERE id < 0) AS empty, EXISTS (SELECT id FROM orders WHERE id < 0) AS found, 1 IN (SELECT id FROM orders WHERE id < 0) AS member"
            fmap (map (map snd)) result `shouldBe` Right [[VNull, VBool False, VBool False]]
            scanTimes "orders" scans `shouldBe` 1

        it "materializes repeated CTE bodies before applying source aliases" $ do
            let query = "WITH t AS (SELECT id, name FROM users) SELECT a.name, b.name FROM t a JOIN t b ON a.id = b.id ORDER BY a.name"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VStr "Alice", VStr "Alice"], [VStr "Bob", VStr "Bob"], [VStr "Carol", VStr "Carol"]]
            scanTimes "users" scans `shouldBe` 1
            sameResultAsUnoptimized query

        it "honours explicit CTE reuse across aliases with different projections" $ do
            -- | 两个别名所需的输出列不同
            let query mode = countedRun ("WITH t AS " ++ mode ++ " (SELECT id, name FROM users) SELECT a.name FROM t a JOIN t b ON a.id = b.id")
                (shared, once) = query "MATERIALIZED"
                (inline, twice) = query "NOT MATERIALIZED"
            fmap (map (map snd)) shared `shouldBe` Right [[VStr name] | name <- ["Alice", "Bob", "Carol"]]
            inline `shouldBe` shared
            scanTimes "users" once `shouldBe` 1
            scanTimes "users" twice `shouldBe` 2
            let (_, repeated) = countedRun "WITH t AS NOT MATERIALIZED (SELECT id FROM users) SELECT a.id FROM t a JOIN t b ON a.id = b.id"
            scanTimes "users" repeated `shouldBe` 2

        it "materializes repeated derived bodies and preserves duplicate rows" $ do
            let query = "SELECT a.user_id, b.user_id FROM (SELECT user_id FROM orders) a JOIN (SELECT user_id FROM orders) b ON a.user_id = b.user_id"
                (result, scans) = countedRun query
            fmap (map (map snd)) result `shouldBe` Right [[VInt 1, VInt 1], [VInt 1, VInt 1], [VInt 2, VInt 2], [VInt 1, VInt 1], [VInt 1, VInt 1]]
            scanTimes "orders" scans `shouldBe` 1
            sameResultAsUnoptimized query

        it "does not materialize unused subqueries or hide execution errors" $ do
            let (result, scans) = countedRun "SELECT (SELECT 1 / 0 FROM orders) FROM users WHERE id < 0"
            result `shouldBe` Right []
            scanTimes "orders" scans `shouldBe` 0
            fst (countedRun "WITH t AS (SELECT 1 / 0 AS bad FROM users) SELECT a.bad FROM t a JOIN t b ON a.bad = b.bad")
                `shouldBe` Left "division by zero"

        it "clears materialization between executions of the same bound query" $ do
            case parseStatement "SELECT (SELECT COUNT(*) FROM orders) AS n" >>= Bound.bindQuery testDB of
                Left err -> expectationFailure err
                Right bound -> do
                    -- \| 两次执行之间修改来源数据
                    let action = do
                            first <- Bound.executeQueryM bound
                            changed <- replaceAll "orders" []
                            second <- Bound.executeQueryM bound
                            pure (first, changed, second)
                    case runCounting action testDB of
                        Left err -> expectationFailure err
                        Right ((first, changed, second), _, scans) -> do
                            first `shouldBe` Right [[("n", VInt 3)]]
                            changed `shouldBe` Right ()
                            second `shouldBe` Right [[("n", VInt 0)]]
                            scanTimes "orders" scans `shouldBe` 2

        it "keeps enclosing rows distinct for raw name-based subquery calls" $ do
            let statement = Select [("value", Col "id")] FromUnit Nothing [] Nothing [] Nothing
                plan = Compute [("value", ScalarSub (Subquery statement ["id"]))] (Scan Nothing "users" Nothing)
            evalRelOp testDB plan `shouldBe` Right [[("value", VInt 1)], [("value", VInt 2)], [("value", VInt 3)]]

        it "executes repeated CTE references through real storage" $
            withTestDatabase $ do
                ipcSql "CREATE TABLE materialized (id int, amount int)" `shouldReturn` Right []
                ipcSql "INSERT INTO materialized (id, amount) VALUES (1, 10), (2, 20)" `shouldReturn` Right []
                ipcSql "WITH t AS (SELECT id, amount FROM materialized) SELECT a.id, a.amount + b.amount AS total FROM t a JOIN t b ON a.id = b.id ORDER BY a.id"
                    `shouldReturn` Right [[("a.id", VInt 1), ("total", VInt 20)], [("a.id", VInt 2), ("total", VInt 40)]]

-- | 记下扫过哪些表的存储：语义与内存实现一致，只是扫描多记一笔
newtype Counting a = Counting {runCounting :: Database -> Either String (a, Database, [String])}

instance Functor Counting where
    fmap f (Counting m) = Counting $ \db -> fmap (\(a, db', log') -> (f a, db', log')) (m db)

instance Applicative Counting where
    pure a = Counting $ \db -> Right (a, db, [])
    Counting mf <*> Counting ma = Counting $ \db -> do
        (f, db1, l1) <- mf db
        (a, db2, l2) <- ma db1
        Right (f a, db2, l1 ++ l2)

instance Monad Counting where
    Counting m >>= k = Counting $ \db -> do
        (a, db1, l1) <- m db
        (b, db2, l2) <- runCounting (k a) db1
        Right (b, db2, l1 ++ l2)

-- | 内存实现的某个动作，转发给 Counting
memory :: MemoryStorage a -> Counting a
memory m = Counting $ \db -> case runMemoryStorage m db of
    Left e -> Left e
    Right (a, db') -> Right (a, db', [])

instance MonadStorage Counting where
    -- \| 纯测试状态在求值期间保持稳定
    withSchemaGuard _ action = action

    -- \| 纯测试状态不受外部结构变更影响
    withWriteSchemaGuard _ action = action

    -- \| 扫描：记一笔表名，其余走内存实现
    scan t = Counting $ \db -> case runMemoryStorage (scan t) db of
        Left e -> Left e
        Right (r, db') -> Right (r, db', [t])

    -- \| 插入：走内存实现
    insert t r = memory (insert t r)

    -- \| 整表替换：走内存实现
    replaceAll t rs = memory (replaceAll t rs)

    -- \| 建表：走内存实现
    createTable name cols = memory (createTable name cols)

    -- \| 删表：走内存实现
    dropTable name = memory (dropTable name)

    -- \| 删列：走内存实现
    dropColumn name col = memory (dropColumn name col)

    -- \| 换结构：走内存实现
    replaceSchema name cols rows = memory (replaceSchema name cols rows)

    -- \| 快照：把当前库原样交出去
    snapshot = Counting $ \db -> Right (Right db, db, [])

-- | 解析一条 SQL 并在计数存储上跑，返回结果与扫描过的表
countedRun :: String -> (Either String [Row], [String])
countedRun input = case parseStatement input of
    Left err -> (Left err, [])
    Right stmt -> case runCounting (runStatementM stmt) testDB of
        Left err -> (Left err, [])
        Right (result, _, scans) -> (result, scans)

-- | 结果里出现了几张表被扫过几次
scanTimes :: String -> [String] -> Int
scanTimes t scans = length [name | name <- scans, name == t]

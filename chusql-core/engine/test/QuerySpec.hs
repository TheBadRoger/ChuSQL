module QuerySpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement, runStatementM)
import ChuSQL.Core.Engine.Algebra.Eval (evalRelOp)
import ChuSQL.Core.Engine.Algebra.Expr (colsInExpr, evalExpr)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..), renderPlan)
import ChuSQL.Core.Engine.Algebra.Optimize (optimize)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Builtin
import ChuSQL.Core.Engine.Semantic (prepare)
import ChuSQL.Core.Engine.Storage.IPC (runIPCStorage)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Control.Monad (void)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Test.Hspec
import TestDatabase
import TestSession

-- 查询、投影、排序、分组与聚合。

-- | 运行查询、投影、排序、分组与聚合测试
spec :: Spec
spec = do
    describe "ORDER BY positions" $ do
        it "sorts the selected output position despite duplicate aliases" $ do
            let sql = "SELECT age AS x, -age AS x FROM users ORDER BY 2 LIMIT 1"
            rowsOf (parseStatement sql >>= runStatement testDB)
                `shouldBe` Right [[("x", VInt 30), ("x", VInt (-30))]]
            sameResultAsUnoptimized sql
            rowsOf (parseStatement "SELECT DISTINCT age AS x, -age AS x FROM users ORDER BY 2 LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("x", VInt 30), ("x", VInt (-30))]]
            rowsOf (parseStatement "SELECT DISTINCT user_id, user_id FROM orders ORDER BY 2 DESC" >>= runStatement testDB)
                `shouldBe` Right [[("user_id", VInt 2), ("user_id", VInt 2)], [("user_id", VInt 1), ("user_id", VInt 1)]]
            rowsOf (parseStatement "SELECT age, age FROM users ORDER BY age LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("age", VInt 17), ("age", VInt 17)]]
        it "preserves ordinal grouping, correlation and delayed projection errors" $ do
            rowsOf (parseStatement "SELECT user_id AS x, count(*) AS x FROM orders GROUP BY user_id ORDER BY 2 DESC" >>= runStatement testDB)
                `shouldBe` Right [[("x", VInt 1), ("x", VInt 2)], [("x", VInt 2), ("x", VInt 1)]]
            rowsOf (parseStatement "SELECT name AS x, 1 / (age - 25) AS x FROM users ORDER BY 1 DESC LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("x", VStr "Carol"), ("x", VInt 0)]]
            rowsOf (parseStatement "SELECT o.id, (SELECT i.age AS x FROM users i WHERE i.id = o.id ORDER BY 1 LIMIT 1) AS age FROM users o ORDER BY 1" >>= runStatement testDB)
                `shouldBe` Right [[("o.id", VInt 1), ("age", VInt 25)], [("o.id", VInt 2), ("age", VInt 17)], [("o.id", VInt 3), ("age", VInt 30)]]
            rowsOf (parseStatement "WITH t(a, b) AS (SELECT age AS x, -age AS x FROM users ORDER BY 2 LIMIT 1) SELECT * FROM t" >>= runStatement testDB)
                `shouldBe` Right [[("t.a", VInt 30), ("t.b", VInt (-30))]]
        it "resolves positions after wildcard expansion and before limiting" $ do
            rowsOf (parseStatement "SELECT * FROM orders ORDER BY 2 DESC, 1 DESC LIMIT 2" >>= runStatement testDB)
                `shouldBe` Right [tableRows orders !! 1, tableRows orders !! 2]
            rowsOf (parseStatement "SELECT DISTINCT user_id + 1 AS k FROM orders ORDER BY 1 DESC" >>= runStatement testDB)
                `shouldBe` Right [[("k", VInt 3)], [("k", VInt 2)]]
        it "rejects zero and positions beyond the output" $ do
            mapM_
                (\sql -> (parseStatement sql >>= runStatement testDB) `shouldSatisfy` either (isInfixOf "outside the select list") (const False))
                ["SELECT id FROM users ORDER BY 0", "SELECT id FROM users ORDER BY 2"]
        it "keeps NULL and equal-key row order when mixing ordinals and aliases" $ do
            let rows =
                    [ [("id", VInt n), ("name", VStr "same"), ("age", value)]
                    | (n, value) <- [(1, VInt 2), (2, VNull), (3, VInt 2)]
                    ]
                db = [("users", users{tableRows = rows})]
                sql = "SELECT id AS x, age AS x, name AS tag FROM users ORDER BY 2, tag"
            rowsOf (parseStatement sql >>= runStatement db)
                `shouldBe` Right
                    [ [("x", VInt 2), ("x", VNull), ("tag", VStr "same")]
                    , [("x", VInt 1), ("x", VInt 2), ("tag", VStr "same")]
                    , [("x", VInt 3), ("x", VInt 2), ("tag", VStr "same")]
                    ]
            fmap (map (drop 1 . map snd) . snd) (parseStatement "SELECT LIST<Int>(1) AS x, id AS x FROM users ORDER BY 1" >>= runStatement testDB)
                `shouldBe` Right [[VInt 1], [VInt 2], [VInt 3]]
            (parseStatement "SELECT age AS x, id AS x FROM users ORDER BY 1, x" >>= runStatement testDB)
                `shouldSatisfy` either (isInfixOf "ambiguous projection alias") (const False)
    describe "SELECT DISTINCT" $ do
        it "deduplicates projected values before ordering and limiting" $ do
            let db = [("orders", orders{tableRows = tableRows orders ++ tableRows orders})]
            rowsOf (parseStatement "SELECT DISTINCT user_id FROM orders ORDER BY user_id DESC LIMIT 2" >>= runStatement db)
                `shouldBe` Right [[("user_id", VInt 2)], [("user_id", VInt 1)]]
            rowsOf (parseStatement "SELECT DISTINCT user_id + 1 AS k FROM orders ORDER BY k LIMIT 2" >>= runStatement db)
                `shouldBe` Right [[("k", VInt 2)], [("k", VInt 3)]]
            rowsOf (parseStatement "SELECT ALL user_id FROM orders" >>= runStatement db)
                `shouldBe` Right (map (filter ((== "user_id") . fst)) (tableRows orders ++ tableRows orders))
        it "merges NULL and equal numeric values while retaining first rows" $ do
            evalRelOp [] (Distinct Unit) `shouldBe` Right [[]]
            let t = users{tableRows = [[("id", v), ("name", VStr "a"), ("age", VInt 1)] | v <- [VNull, VNull, VInt 1, VFloat 1, VInt 2]]}
            evalRelOp [("users", t)] (Distinct (Project ["id"] (Scan Nothing "users" Nothing)))
                `shouldBe` Right [[("id", VNull)], [("id", VInt 1)], [("id", VInt 2)]]
        it "keeps all distinct columns when an outer query projects fewer" $ do
            rowsOf (parseStatement "SELECT d.user_id FROM (SELECT DISTINCT user_id, product FROM orders) AS d" >>= runStatement testDB)
                `shouldBe` Right [[("d.user_id", VInt 1)], [("d.user_id", VInt 2)], [("d.user_id", VInt 1)]]
            rowsOf (parseStatement "WITH d(k) AS (SELECT DISTINCT user_id FROM orders) SELECT k FROM d" >>= runStatement testDB)
                `shouldBe` Right [[("d.k", VInt 1)], [("d.k", VInt 2)]]
        it "supports aggregates, empty inputs and output aliases" $ do
            rowsOf (parseStatement "SELECT DISTINCT COUNT(*) AS n FROM orders" >>= runStatement testDB)
                `shouldBe` Right [[("n", VInt 3)]]
            rowsOf (parseStatement "SELECT DISTINCT user_id FROM orders WHERE user_id = 99" >>= runStatement testDB)
                `shouldBe` Right []
            rowsOf (parseStatement "SELECT DISTINCT user_id AS k FROM orders ORDER BY user_id" >>= runStatement testDB)
                `shouldBe` Right [[("k", VInt 1)], [("k", VInt 2)]]
        it "accepts composite values with derived equality and hash capabilities" $ do
            let result = parseStatement "SELECT DISTINCT LIST<Int>(1) AS xs" >>= runStatement []
            fmap (length . snd) result `shouldBe` Right 1
        it "evaluates correlated DISTINCT subqueries with the outer binding" $ do
            rowsOf (parseStatement "SELECT u.id FROM users u WHERE u.id IN (SELECT DISTINCT o.user_id FROM orders o WHERE o.user_id = u.id)" >>= runStatement testDB)
                `shouldBe` Right [[("u.id", VInt 1)], [("u.id", VInt 2)]]
        it "rejects sorting by values excluded from the distinct output" $ do
            let result = parseStatement "SELECT DISTINCT user_id FROM orders ORDER BY product" >>= runStatement testDB
            result `shouldSatisfy` either (isInfixOf "must appear in the select list") (const False)

    describe "ChuSQL.Core.Engine (派生表)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- values：只取结果里的值
            values input = fmap (map (map snd)) (sql input)
        it "parses a derived table with an alias" $ do
            parseStatement "SELECT d.name FROM (SELECT name FROM users) d"
                `shouldBe` Right
                    ( Select
                        { selectItems = [("d.name", Col "d.name")]
                        , selectFrom =
                            FromSubquery Automatic
                                (Just "d")
                                (Select [("name", Col "name")] (FromTable Nothing "users") Nothing [] Nothing [] Nothing)
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Nothing
                        }
                    )

        it "requires an alias for a derived table" $ do
            parseStatement "SELECT name FROM (SELECT name FROM users)" `shouldSatisfy` isLeft

        it "parses a derived table on the right of a JOIN" $ do
            fmap selectFrom (parseStatement "SELECT d.name FROM users u JOIN (SELECT name FROM users) d ON u.name = d.name")
                `shouldBe` Right
                    ( FromJoin
                        InnerJoin
                        (FromTable (Just "u") "users")
                        (FromSubquery Automatic (Just "d") (Select [("name", Col "name")] (FromTable Nothing "users") Nothing [] Nothing [] Nothing))
                        (Eq (Col "u.name") (Col "d.name"))
                    )

        it "parses a projection alias" $ do
            parseStatement "SELECT count(*) AS total FROM orders"
                `shouldBe` Right
                    ( Select
                        [("total", CountAll)]
                        (FromTable Nothing "orders")
                        Nothing
                        []
                        Nothing
                        []
                        Nothing
                    )

        it "runs a derived table as a source" $ do
            values "SELECT d.name FROM (SELECT name FROM users) d"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "expands the star of a derived table" $ do
            sql "SELECT * FROM (SELECT id, name FROM users) d"
                `shouldBe` Right
                    [ [("d.id", VInt 1), ("d.name", VStr "Alice")]
                    , [("d.id", VInt 2), ("d.name", VStr "Bob")]
                    , [("d.id", VInt 3), ("d.name", VStr "Carol")]
                    ]

        it "joins a derived table with a table" $ do
            values "SELECT o.id FROM (SELECT id FROM users WHERE age > 20) d JOIN orders o ON o.user_id = d.id ORDER BY o.id"
                `shouldBe` Right [[VInt 1], [VInt 3]]

        it "runs an aggregate inside a derived table" $ do
            values "SELECT d.total FROM (SELECT user_id, count(*) AS total FROM orders GROUP BY user_id) d ORDER BY d.total"
                `shouldBe` Right [[VInt 1], [VInt 2]]

        it "runs a derived table inside a derived table" $ do
            values "SELECT inner_d.name FROM (SELECT d.name FROM (SELECT name FROM users) d WHERE d.name = 'Bob') inner_d"
                `shouldBe` Right [[VStr "Bob"]]

        it "keeps a projection alias outside a derived table" $ do
            sql "SELECT count(*) AS total FROM orders" `shouldBe` Right [[("total", VInt 3)]]

        it "rejects duplicate column names in a derived table" $ do
            sql "SELECT d.name FROM (SELECT name, name FROM users) d" `shouldSatisfy` isLeft

        it "does not let a derived table see outer columns" $ do
            sql "SELECT d.name FROM users u JOIN (SELECT name FROM users WHERE id = u.id) d ON u.name = d.name"
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (WITH)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- values：只取结果里的值
            values input = fmap (map (map snd)) (sql input)
        it "parses a CTE into a derived table" $ do
            parseStatement "WITH t AS (SELECT name FROM users) SELECT t.name FROM t"
                `shouldBe` Right
                    ( Select
                        { selectItems = [("t.name", Col "t.name")]
                        , selectFrom =
                            FromSubquery Automatic
                                (Just "t")
                                (Select [("name", Col "name")] (FromTable Nothing "users") Nothing [] Nothing [] Nothing)
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Nothing
                        }
                    )

        it "runs a CTE as a source" $ do
            values "WITH t AS (SELECT name FROM users) SELECT t.name FROM t"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "refers to an earlier CTE inside the next one" $ do
            values "WITH young AS (SELECT name FROM users WHERE age < 20), picked AS (SELECT y.name FROM young y) SELECT p.name FROM picked p"
                `shouldBe` Right [[VStr "Bob"]]

        it "renames the output columns of a CTE" $ do
            values "WITH t(who) AS (SELECT name FROM users) SELECT t.who FROM t ORDER BY t.who"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "keeps source ordering when renaming repeated CTE columns" $ do
            values "WITH t(first, second) AS (SELECT name, name FROM users ORDER BY name DESC LIMIT 1) SELECT first, second FROM t"
                `shouldBe` Right [[VStr "Carol", VStr "Carol"]]

        it "renames expression ordering aliases with CTE columns" $ do
            values "WITH t(next_age) AS (SELECT age + 1 AS years FROM users ORDER BY years DESC LIMIT 1) SELECT next_age FROM t"
                `shouldBe` Right [[VInt 31]]

        it "takes a bare column from a CTE" $ do
            values "WITH t(who) AS (SELECT name FROM users) SELECT who FROM t ORDER BY who"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "runs a CTE inside an IN subquery" $ do
            values "WITH grown AS (SELECT id FROM users WHERE age > 20) SELECT name FROM users WHERE id IN (SELECT id FROM grown) ORDER BY name"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"]]

        it "joins a CTE with itself" $ do
            values "WITH t AS (SELECT id, name FROM users) SELECT a.name FROM t a JOIN t b ON a.id = b.id ORDER BY a.name"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "keeps a CTE inside a derived table" $ do
            values "SELECT d.name FROM (WITH t AS (SELECT name FROM users) SELECT t.name FROM t) d"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]

        it "rejects a column list that does not match" $ do
            sql "WITH t(a, b) AS (SELECT name FROM users) SELECT t.a FROM t" `shouldSatisfy` isLeft

        it "reports an unknown table for a forward reference" $ do
            sql "WITH a AS (SELECT b.name FROM b), b AS (SELECT name FROM users) SELECT a.name FROM a"
                `shouldSatisfy` isLeft

        it "reports an unknown table for a name that is not a CTE" $ do
            sql "WITH t AS (SELECT name FROM users) SELECT x.name FROM x" `shouldSatisfy` isLeft

        it "uses only the last generation, including duplicate paths and empty anchors" $ do
            values "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM t WHERE n<4) SELECT n FROM t"
                `shouldBe` Right [[VInt n] | n <- [1..4]]
            values "WITH RECURSIVE t(n) AS (SELECT age FROM users WHERE id<0 UNION ALL SELECT n FROM t) SELECT n FROM t"
                `shouldBe` Right []
            values "WITH RECURSIVE t(n) AS (SELECT 1 FROM users UNION ALL SELECT n+1 FROM t WHERE n<2) SELECT n FROM t"
                `shouldBe` Right (replicate 3 [VInt 1] ++ replicate 3 [VInt 2])
        it "deduplicates the anchor and stops on cycles with UNION" $ do
            values "WITH RECURSIVE t(n) AS (SELECT 1 FROM users UNION SELECT 3-n FROM t), copy AS (SELECT n FROM t) SELECT n FROM copy ORDER BY n"
                `shouldBe` Right [[VInt 1], [VInt 2]]
            values "WITH RECURSIVE t(n) AS (SELECT NULL UNION SELECT n FROM t) SELECT n FROM t"
                `shouldBe` Right [[VNull]]
        it "binds the recursive term even without input and bounds nontermination" $ do
            sql "WITH RECURSIVE t(n) AS (SELECT id FROM users WHERE id<0 UNION SELECT name FROM t) SELECT n FROM t" `shouldSatisfy` isLeft
            sql "WITH RECURSIVE t(n) AS (SELECT id FROM users WHERE id<0 UNION SELECT 'bad' FROM t) SELECT n FROM t" `shouldSatisfy` isLeft
            sql "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n FROM t) SELECT n FROM t"
                `shouldBe` Left "recursion_limit: depth exceeds 1000"
            sql "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT t.n FROM t JOIN users u ON u.id<3) SELECT n FROM t"
                `shouldBe` Left "recursion_limit: rows exceed 100000"
        it "returns changed rows once and exposes the staged state to later clauses" $ do
            let transfer = parseStatement "WITH a AS (DELETE FROM users RETURNING *) INSERT INTO users SELECT * FROM a"
            void (transfer >>= prepare testDB) `shouldBe` Right ()
            values "WITH a AS (INSERT INTO users (id,name,age) VALUES (1,'D',18) RETURNING id), b AS (DELETE FROM users WHERE age=18 RETURNING name) SELECT name FROM users WHERE id=1"
                `shouldBe` Right [[VStr "Alice"]]
            values "WITH a AS (UPDATE users SET age=age+1 WHERE id=1 RETURNING id,age), b AS (DELETE FROM users WHERE id IN (SELECT id FROM a) RETURNING age) SELECT age FROM b"
                `shouldBe` Right [[VInt 26]]
            values "WITH a(n) AS (INSERT INTO users (id,name,age) VALUES (4,'D',18) RETURNING age+1) SELECT x.n FROM a x JOIN a y ON x.n=y.n"
                `shouldBe` Right [[VInt 19]]

    describe "ChuSQL.Core.Engine (比较运算符)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- values：只取结果里的值
            values input = fmap (map (map snd)) (sql input)

        it "parses >= into GtE" $ do
            parseStatement "SELECT name FROM users WHERE age >= 18"
                `shouldBe` Right (Select [("name", Col "name")] (FromTable Nothing "users") (Just (GtE (Col "age") (LitInt 18))) [] Nothing [] Nothing)

        it "parses <= into LtE" $ do
            parseStatement "SELECT name FROM users WHERE age <= 30"
                `shouldBe` Right (Select [("name", Col "name")] (FromTable Nothing "users") (Just (LtE (Col "age") (LitInt 30))) [] Nothing [] Nothing)

        it "parses <> and != into the same node" $ do
            sql "SELECT name FROM users WHERE age <> 17"
                `shouldBe` sql "SELECT name FROM users WHERE age != 17"
            values "SELECT name FROM users WHERE age <> 17 ORDER BY name"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"]]

        it "runs >= and <=" $ do
            values "SELECT name FROM users WHERE age >= 25 ORDER BY name"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"]]
            values "SELECT name FROM users WHERE age <= 20" `shouldBe` Right [[VStr "Bob"]]

        it "keeps comparisons with NULL three-valued" $ do
            executeOperator OpGtE [VNull, VInt 1] `shouldBe` Right VNull
            executeOperator OpLtE [VInt 1, VNull] `shouldBe` Right VNull
            executeOperator OpNe [VNull, VInt 1] `shouldBe` Right VNull
            executeOperator OpGtE [VInt 1, VFloat 1.0] `shouldBe` Right (VBool True)
            executeOperator OpNe [VInt 1, VFloat 1.0] `shouldBe` Right (VBool False)

        it "rewrites >= and <= into an inclusive index range" $ do
            let stat rows distinct =
                    TableMeta rows [(c, d, False) | (c, d) <- distinct] []
                dbWith m = [("users", Table "users" [("id", TInt), ("name", TStr)] [] (Just m) Nothing Nothing)]
                indexed = dbWith (stat 10000 [("id", 10000)] ["id"])
                low = Filter (GtE (Col "id") (LitInt 2)) (Scan Nothing "users" Nothing)
                both = Filter (And (GtE (Col "id") (LitInt 1)) (LtE (Col "id") (LitInt 3))) (Scan Nothing "users" Nothing)
                halfOpenTop = Filter (And (GtE (Col "id") (LitInt 1)) (Lt (Col "id") (LitInt 3))) (Scan Nothing "users" Nothing)
                halfOpenBottom = Filter (And (Gt (Col "id") (LitInt 1)) (LtE (Col "id") (LitInt 3))) (Scan Nothing "users" Nothing)
            optimize indexed low `shouldBe` Range Nothing "users" "id" (Just (VInt 2, True)) Nothing
            optimize indexed both
                `shouldBe` Range Nothing "users" "id" (Just (VInt 1, True)) (Just (VInt 3, True))
            -- 开区间那一端标记取反
            optimize indexed halfOpenTop
                `shouldBe` Range Nothing "users" "id" (Just (VInt 1, True)) (Just (VInt 3, False))
            optimize indexed halfOpenBottom
                `shouldBe` Range Nothing "users" "id" (Just (VInt 1, False)) (Just (VInt 3, True))
            optimize indexed (Filter (LtE (Col "id") (LitInt 9)) (Scan Nothing "users" Nothing))
                `shouldBe` Range Nothing "users" "id" Nothing (Just (VInt 9, True))
            -- 统计说索引不划算时保持原样，交给全表扫
            optimize (dbWith (stat 10000 [("id", 10000)] [])) low `shouldBe` low

        it "uses an inclusive range on the real storage" $ withTestDatabase $ do
            _ <- runIPCStorage (runStatementM (CreateTable "rng_t" [("id", TInt), ("code", TInt)]))
            _ <-
                runIPCStorage
                    ( runStatementM
                        ( Insert
                            "rng_t"
                            ["id", "code"]
                            [ [LitInt 1, LitInt 500]
                            , [LitInt 2, LitInt 501]
                            , [LitInt 3, LitInt 502]
                            , [LitInt 4, LitInt 503]
                            ]
                        )
                    )
            _ <- runIPCStorage (runStatementM (CreateIndex "rng_t" "code"))
            -- ids：按条件取 id，只比较值
            let ids cond =
                    fmap (map (map snd))
                        <$> runIPCStorage (runStatementM (makeSelect ["id"] "rng_t" (Just cond)))
            ids (And (GtE (Col "code") (LitInt 501)) (LtE (Col "code") (LitInt 502)))
                `shouldReturn` Right [[VInt 2], [VInt 3]]
            -- 闭端含边界、开端不含边界
            ids (And (Gt (Col "code") (LitInt 501)) (LtE (Col "code") (LitInt 502)))
                `shouldReturn` Right [[VInt 3]]
            ids (And (GtE (Col "code") (LitInt 501)) (Lt (Col "code") (LitInt 502)))
                `shouldReturn` Right [[VInt 2]]
            ids (And (Gt (Col "code") (LitInt 501)) (Lt (Col "code") (LitInt 502)))
                `shouldReturn` Right []

    describe "ChuSQL.Core.Engine (ANY / ALL)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- values：只取结果里的值
            values input = fmap (map (map snd)) (sql input)

        it "parses > ANY into a quantified comparison" $ do
            parseStatement "SELECT name FROM users WHERE age > ANY (SELECT age FROM orders)"
                `shouldBe` Right (Select [("name", Col "name")] (FromTable Nothing "users") (Just (QuantCmp CmpGt (Col "age") (Subquery (Select [("age", Col "age")] (FromTable Nothing "orders") Nothing [] Nothing [] Nothing) []) AnyQ)) [] Nothing [] Nothing)

        it "parses <> ALL into a quantified comparison" $ do
            parseStatement "SELECT name FROM users WHERE age <> ALL (SELECT age FROM orders)"
                `shouldBe` Right (Select [("name", Col "name")] (FromTable Nothing "users") (Just (QuantCmp CmpNe (Col "age") (Subquery (Select [("age", Col "age")] (FromTable Nothing "orders") Nothing [] Nothing [] Nothing) []) AllQ)) [] Nothing [] Nothing)

        it "still reads plain comparisons" $ do
            values "SELECT name FROM users WHERE age > 20 ORDER BY name"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"]]

        it "satisfies ANY when at least one row matches" $ do
            values "SELECT name FROM users WHERE age > ANY (SELECT age FROM users WHERE name = 'Bob')"
                `shouldBe` Right [[VStr "Alice"], [VStr "Carol"]]
            values "SELECT name FROM users WHERE age = ANY (SELECT age FROM users WHERE name = 'Bob')"
                `shouldBe` Right [[VStr "Bob"]]

        it "satisfies ALL only when every row matches" $ do
            values "SELECT name FROM users WHERE age >= ALL (SELECT age FROM users)"
                `shouldBe` Right [[VStr "Carol"]]
            values "SELECT name FROM users WHERE age > ALL (SELECT age FROM users)" `shouldBe` Right []

        it "treats an empty subquery as true for ALL and false for ANY" $ do
            values "SELECT name FROM users WHERE age > ALL (SELECT age FROM users WHERE name = 'Nobody')"
                `shouldBe` Right [[VStr "Alice"], [VStr "Bob"], [VStr "Carol"]]
            values "SELECT name FROM users WHERE age > ANY (SELECT age FROM users WHERE name = 'Nobody')"
                `shouldBe` Right []

        it "keeps NULL in the subquery three-valued" $ do
            values "SELECT name FROM users WHERE age > ANY (SELECT NULL)" `shouldBe` Right []
            values "SELECT name FROM users WHERE age > ALL (SELECT NULL)" `shouldBe` Right []

        it "agrees with IN on the equality form" $ do
            sql "SELECT name FROM users WHERE id = ANY (SELECT id FROM orders)"
                `shouldBe` sql "SELECT name FROM users WHERE id IN (SELECT id FROM orders)"

        it "rejects a multi-column or mistyped quantifier subquery" $ do
            isLeft (sql "SELECT name FROM users WHERE age > ANY (SELECT id, name FROM users)")
                `shouldBe` True
            isLeft (sql "SELECT name FROM users WHERE name > ANY (SELECT id FROM users)")
                `shouldBe` True

    describe "ChuSQL.Core.Engine (SELECT)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- values：只取结果里的值
            values input = fmap (map (map snd)) (sql input)
        it "skips line comments between tokens and at EOF" $ do
            sql "-- start\nSELECT name -- list\nFROM users -- end" `shouldBe` sql "SELECT name FROM users"
        it "skips block comments in lists and WHERE" $ do
            sql "/* start */ SELECT name/* a */, age FROM users WHERE age/* b */>18/* end */"
                `shouldBe` sql "SELECT name, age FROM users WHERE age > 18"
        it "preserves comment markers in strings" $ do
            values "SELECT 'a--b', '/*x*/'" `shouldBe` Right [[VStr "a--b", VStr "/*x*/"]]
        it "reports the position of an unterminated block comment" $ do
            parseStatement "SELECT name FROM users /*"
                `shouldSatisfy` either (\err -> "<query>:1:" `isInfixOf` err && "end of input" `isInfixOf` err) (const False)
        it "evaluates multiplication before addition and comparison" $ do
            values "SELECT 1 + 2 * 3 = 7" `shouldBe` Right [[VBool True]]
        it "honours parentheses and unary minus" $ do
            values "SELECT -(1 + 2) * 3, 5 - -2" `shouldBe` Right [[VInt (-9), VInt 7]]
        it "evaluates arithmetic projections and predicates" $ do
            values "SELECT age + 1 FROM users WHERE age + 1 > 25" `shouldBe` Right [[VInt 26], [VInt 31]]
        it "uses left associative subtraction and integer division" $ do
            values "SELECT 10 - 3 - 2, -7 / 2, 12 / 3 * 2" `shouldBe` Right [[VInt 5, VInt (-3), VInt 8]]
        it "returns division by zero as Left" $ do
            sql "SELECT 1 / 0" `shouldSatisfy` either (isInfixOf "division by zero") (const False)
        it "rejects arithmetic type errors in SELECT" $ do
            sql "SELECT name + 1 FROM users" `shouldSatisfy` either (isInfixOf "SELECT: operator needs TInt") (const False)
        it "checks arithmetic columns even for empty tables" $ do
            (parseStatement "SELECT age + missing FROM users" >>= rowsOf . runStatement emptyDB)
                `shouldSatisfy` either (isInfixOf "unknown column") (const False)
        it "accepts default table prefixes with identical results" $ do
            sql "SELECT users.name FROM users WHERE users.id = 1" `shouldBe` sql "SELECT name FROM users WHERE id = 1"
        it "resolves default prefixes in JOIN" $ do
            values "SELECT users.name, orders.product FROM users JOIN orders ON users.id = orders.user_id"
                `shouldBe` Right [[VStr "Alice", VStr "Book"], [VStr "Alice", VStr "Cup"], [VStr "Bob", VStr "Pen"]]
        it "rejects ambiguous bare JOIN columns" $ do
            sql "SELECT id FROM users JOIN orders ON users.id = orders.user_id"
                `shouldSatisfy` either (isInfixOf "ambiguous column") (const False)
        it "accepts AS and keeps explicit aliases" $ do
            sql "SELECT u.name FROM users AS u WHERE u.id = 1" `shouldBe` Right [[("u.name", VStr "Alice")]]
        it "resolves bare columns in aliased queries" $ do
            sql "SELECT name FROM users u WHERE id = 1" `shouldBe` sql "SELECT u.name FROM users u WHERE u.id = 1"
        it "sorts by default qualified columns" $ do
            sql "SELECT name FROM users ORDER BY users.age" `shouldBe` sql "SELECT name FROM users ORDER BY age"
        it "finds every column inside arithmetic" $ do
            colsInExpr (Add (Neg (Col "a")) (Sub (Mul (Col "b") (Col "c")) (Div (Col "d") (Col "e"))))
                `shouldBe` ["a", "b", "c", "d", "e"]
        it "returns runtime arithmetic type errors" $ do
            evalExpr (Add (LitStr "x") (LitInt 1)) [] `shouldBe` Left "type error: expected two numbers"
            evalExpr (Div (LitInt 1) (LitBool False)) [] `shouldBe` Left "type error: expected two numbers"
            evalExpr (Neg (LitStr "x")) [] `shouldBe` Left "type error: expected a number"
        it "returns division overflow without throwing" $ do
            evalExpr (Div (LitInt minBound) (LitInt (-1))) [] `shouldBe` Left "integer division overflow"
        it "folds arithmetic constants in projections" $ do
            let plan = Compute [("answer", Add (LitInt 1) (Mul (LitInt 2) (LitInt 3)))] Unit
            optimize testDB plan `shouldBe` Compute [("answer", LitInt 7)] Unit
        it "preserves division errors during folding" $ do
            let plan = Compute [("bad", Div (LitInt 1) (Sub (LitInt 2) (LitInt 2)))] Unit
            evalRelOp testDB (optimize testDB plan) `shouldBe` Left "division by zero"
        it "preserves arithmetic JOIN results and order during optimization" $ do
            let plan = do
                    q <- parseStatement "SELECT u.name, o.product, u.age + 1 FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age + 1 > 20"
                    prepare testDB q >>= translate
            case plan of
                Left err -> expectationFailure err
                Right p -> do
                    let expected = Right [[("u.name", VStr "Alice"), ("o.product", VStr "Book"), ("u.age + 1", VInt 26)], [("u.name", VStr "Alice"), ("o.product", VStr "Cup"), ("u.age + 1", VInt 26)]]
                    evalRelOp testDB p `shouldBe` expected
                    evalRelOp testDB (optimize testDB p) `shouldBe` expected
        it "rejects ambiguous WHERE and ORDER BY columns" $ do
            sql "SELECT users.name FROM users JOIN orders ON users.id = orders.user_id WHERE id = 1"
                `shouldSatisfy` either (isInfixOf "ambiguous column") (const False)
            sql "SELECT users.name FROM users JOIN orders ON users.id = orders.user_id ORDER BY id"
                `shouldSatisfy` either (isInfixOf "ambiguous column") (const False)
        it "does not accept the table prefix after an explicit alias" $ do
            sql "SELECT users.name FROM users u" `shouldSatisfy` either (isInfixOf "unknown column") (const False)
        it "rejects duplicate qualifiers instead of selecting the first column" $ do
            sql "SELECT users.name FROM users JOIN users ON users.id = users.id"
                `shouldSatisfy` either (isInfixOf "ambiguous column") (const False)
        it "keeps default-qualified no-index lookup results" $ do
            sql "SELECT users.name FROM users WHERE users.age = 25" `shouldBe` Right [[("name", VStr "Alice")]]
        it "updates columns with arithmetic" $ do
            case parseStatement "UPDATE users SET age = age + 1 WHERE id = 1" >>= runStatement testDB of
                Left err -> expectationFailure err
                Right (db, _) -> rowsOf (runStatement db (makeSelect ["age"] "users" (Just (Eq (Col "id") (LitInt 1))))) `shouldBe` Right [[("age", VInt 26)]]
        it "inserts arithmetic and negative values" $ do
            case parseStatement "INSERT INTO users (id, name, age) VALUES (4, 'a--b/*c*/', -2 + 1)" >>= runStatement testDB of
                Left err -> expectationFailure err
                Right (db, _) -> rowsOf (runStatement db (makeSelect ["age"] "users" (Just (Eq (Col "id") (LitInt 4))))) `shouldBe` Right [[("age", VInt (-1))]]
        it "rejects arithmetic types in empty-table predicates" $ do
            (parseStatement "SELECT name FROM users WHERE name + 1 > 90" >>= rowsOf . runStatement emptyDB)
                `shouldSatisfy` either (isInfixOf "WHERE: operator needs TInt") (const False)
        it "rejects wildcard without FROM" $ do
            sql "SELECT *" `shouldBe` Left "SELECT: * requires FROM"
        it "applies WHERE and LIMIT to the unit row" $ do
            values "SELECT 1 + 2 WHERE FALSE" `shouldBe` Right []
            values "SELECT 1 + 2 LIMIT 0" `shouldBe` Right []
        it "does not move division errors ahead of an empty JOIN" $ do
            let db = [(n, if n == "orders" then t{tableRows = []} else t) | (n, t) <- testDB]
                plan = parseStatement "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age / 0 > 1" >>= prepare db >>= translate
            case plan of
                Left err -> expectationFailure err
                Right p -> do
                    evalRelOp db p `shouldBe` Right []
                    evalRelOp db (optimize db p) `shouldBe` Right []
        it "does not hide JOIN division errors with a pushed predicate" $ do
            let plan = parseStatement "SELECT u.name FROM users u JOIN orders o ON u.id / 0 = o.user_id WHERE u.age > 100" >>= prepare testDB >>= translate
            case plan of
                Left err -> expectationFailure err
                Right p -> do
                    evalRelOp testDB p `shouldBe` Left "division by zero"
                    evalRelOp testDB (optimize testDB p) `shouldBe` Left "division by zero"
        it "keeps default JOIN wildcard headers unambiguous" $ do
            fmap (map (map fst)) (sql "SELECT * FROM users JOIN orders ON users.id = orders.user_id LIMIT 1")
                `shouldBe` Right [["users.id", "users.name", "users.age", "orders.id", "orders.user_id", "orders.product"]]
        it "returns all rows without WHERE" $ do
            rowsOf (runStatement testDB (makeSelect ["*"] "users" Nothing))
                `shouldBe` Right
                    [ [("id", VInt 1), ("name", VStr "Alice"), ("age", VInt 25)]
                    , [("id", VInt 2), ("name", VStr "Bob"), ("age", VInt 17)]
                    , [("id", VInt 3), ("name", VStr "Carol"), ("age", VInt 30)]
                    ]

        it "filters with WHERE" $ do
            rowsOf
                ( runStatement
                    testDB
                    ( makeSelect
                        ["name"]
                        "users"
                        (Just (Gt (Col "age") (LitInt 18)))
                    )
                )
                `shouldBe` Right
                    [ [("name", VStr "Alice")]
                    , [("name", VStr "Carol")]
                    ]

        it "projects only the requested columns" $ do
            rowsOf (runStatement testDB (makeSelect ["name"] "users" Nothing))
                `shouldBe` Right
                    [ [("name", VStr "Alice")]
                    , [("name", VStr "Bob")]
                    , [("name", VStr "Carol")]
                    ]

        it "returns Left for an unknown table" $ do
            runStatement testDB (makeSelect ["name"] "nonexistent" Nothing)
                `shouldSatisfy` isLeft

        it "returns Left for an unknown projected column" $ do
            runStatement testDB (makeSelect ["nope"] "users" Nothing)
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (ORDER BY)" $ do
        it "sorts projection aliases with source keys and LIMIT" $ do
            let query = "SELECT age + 1 AS next, name FROM users ORDER BY next DESC, name LIMIT 2"
            rowsOf (parseStatement query >>= runStatement testDB)
                `shouldBe` Right [[("next", VInt 31), ("name", VStr "Carol")], [("next", VInt 26), ("name", VStr "Alice")]]
            sameResultAsUnoptimized query
        it "prefers output aliases over same-named source columns" $
            rowsOf (parseStatement "SELECT -age AS age FROM users ORDER BY age LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("age", VInt (-30))]]
        it "evaluates non-ordering projections after LIMIT" $ do
            rowsOf (parseStatement "SELECT name AS who, 1 / (age - 25) AS value FROM users ORDER BY who DESC LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("who", VStr "Carol"), ("value", VInt 0)]]
            rowsOf (parseStatement "SELECT 1 / 0 AS bad FROM users ORDER BY bad LIMIT 0" >>= runStatement testDB)
                `shouldSatisfy` isLeft
        it "sorts aggregate aliases and rejects ungrouped source sort keys" $ do
            rowsOf (parseStatement "SELECT user_id, count(*) AS total FROM orders GROUP BY user_id ORDER BY total DESC" >>= runStatement testDB)
                `shouldBe` Right [[("user_id", VInt 1), ("total", VInt 2)], [("user_id", VInt 2), ("total", VInt 1)]]
            (parseStatement "SELECT count(*) AS total FROM users ORDER BY age" >>= runStatement testDB)
                `shouldSatisfy` isLeft
        it "keeps ordering aliases when a CTE renames its outputs" $
            rowsOf (parseStatement "WITH t(x) AS (SELECT age + 1 AS next FROM users ORDER BY next DESC LIMIT 1) SELECT x FROM t" >>= runStatement testDB)
                `shouldBe` Right [[("t.x", VInt 31)]]
        it "rejects duplicate ordering aliases without changing duplicate outputs" $ do
            (parseStatement "SELECT age AS x, id AS x FROM users ORDER BY x" >>= runStatement testDB)
                `shouldSatisfy` either (isInfixOf "ambiguous projection alias") (const False)
            rowsOf (parseStatement "SELECT age AS x, id AS x, name AS who FROM users ORDER BY who LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right [[("x", VInt 25), ("x", VInt 1), ("who", VStr "Alice")]]
        it "parses ORDER BY DESC" $ do
            case parseStatement "SELECT name FROM users ORDER BY age DESC" of
                Right q -> selectOrderBy q `shouldBe` [(OrderColumn "age", Desc)]
                Left err -> expectationFailure err

        it "defaults to ASC" $ do
            case parseStatement "SELECT name FROM users ORDER BY age" of
                Right q -> selectOrderBy q `shouldBe` [(OrderColumn "age", Asc)]
                Left err -> expectationFailure err

        it "parses multiple ORDER BY columns" $ do
            case parseStatement "SELECT name FROM users ORDER BY age DESC, name ASC" of
                Right q -> selectOrderBy q `shouldBe` [(OrderColumn "age", Desc), (OrderColumn "name", Asc)]
                Left err -> expectationFailure err

        it "executes ORDER BY age ASC" $ do
            let q =
                    Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom = FromTable Nothing "users"
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = [(OrderColumn "age", Asc)]
                        , selectLimit = Nothing
                        }
            rowsOf (runStatement testDB q)
                `shouldBe` Right
                    [ [("name", VStr "Bob")]
                    , [("name", VStr "Alice")]
                    , [("name", VStr "Carol")]
                    ]

        it "executes ORDER BY age DESC" $ do
            let q =
                    Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom = FromTable Nothing "users"
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = [(OrderColumn "age", Desc)]
                        , selectLimit = Nothing
                        }
            rowsOf (runStatement testDB q)
                `shouldBe` Right
                    [ [("name", VStr "Carol")]
                    , [("name", VStr "Alice")]
                    , [("name", VStr "Bob")]
                    ]

    describe "ChuSQL.Core.Engine (LIMIT)" $ do
        it "parses LIMIT" $ do
            case parseStatement "SELECT * FROM users LIMIT 2" of
                Right q -> selectLimit q `shouldBe` Just 2
                Left err -> expectationFailure err

        it "parses LIMIT after ORDER BY" $ do
            case parseStatement "SELECT * FROM users ORDER BY age DESC LIMIT 1" of
                Right q -> do
                    selectOrderBy q `shouldBe` [(OrderColumn "age", Desc)]
                    selectLimit q `shouldBe` Just 1
                Left err -> expectationFailure err

        it "executes LIMIT without ORDER BY" $ do
            let q =
                    Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom = FromTable Nothing "users"
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Just 2
                        }
            rowsOf (runStatement testDB q)
                `shouldBe` Right
                    [ [("name", VStr "Alice")]
                    , [("name", VStr "Bob")]
                    ]

        it "executes LIMIT with ORDER BY" $ do
            let q =
                    Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom = FromTable Nothing "users"
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = [(OrderColumn "age", Desc)]
                        , selectLimit = Just 2
                        }
            rowsOf (runStatement testDB q)
                `shouldBe` Right
                    [ [("name", VStr "Carol")]
                    , [("name", VStr "Alice")]
                    ]

        it "executes LIMIT 0" $ do
            let q =
                    Select
                        { selectItems = [("name", Col "name")]
                        , selectFrom = FromTable Nothing "users"
                        , selectWhere = Nothing
                        , selectGroupBy = []
                        , selectHaving = Nothing
                        , selectOrderBy = []
                        , selectLimit = Just 0
                        }
            rowsOf (runStatement testDB q)
                `shouldBe` Right []

        it "keeps errors when LIMIT wraps a projection" $ do
            let projection = Compute [("value", Div (LitInt 1) (Sub (Col "age") (LitInt 17)))] (Scan Nothing "users" Nothing)
            evalRelOp testDB (Limit 1 projection) `shouldBe` Left "division by zero"
            evalRelOp testDB (Limit 0 projection) `shouldBe` Left "division by zero"
            evalRelOp testDB (Limit 1 (Compute [("name", Col "name")] (Scan Nothing "users" Nothing)))
                `shouldBe` Right [[("name", VStr "Alice")]]

        it "keeps filter errors beyond LIMIT without changing matching row order" $ do
            -- \| 解析并执行过滤截断查询
            let query text = parseStatement text >>= rowsOf . runStatement testDB
            query "SELECT name FROM users WHERE 100 / (age - 17) > 0 LIMIT 1" `shouldBe` Left "division by zero"
            query "SELECT name FROM users WHERE 100 / (age - 17) > 0 LIMIT 0" `shouldBe` Left "division by zero"
            query "SELECT name FROM users WHERE age > 20 LIMIT 1" `shouldBe` Right [[("name", VStr "Alice")]]

        it "rejects negative LIMIT" $ do
            parseStatement "SELECT * FROM users LIMIT -1"
                `shouldSatisfy` isLeft

    describe "ChuSQL.Core.Engine (聚合与 GROUP BY)" $ do
        -- sql：在默认库上跑 SQL 取结果行
        let sql input = parseStatement input >>= rowsOf . runStatement testDB
            -- sqlDb：在指定库上跑 SQL
            sqlDb db input = parseStatement input >>= rowsOf . runStatement db
            -- vals：只取结果里的值
            vals input = fmap (map (map snd)) (sql input)

        it "counts rows without GROUP BY" $ do
            vals "SELECT COUNT(*) FROM users" `shouldBe` Right [[VInt 3]]

        it "counts only the non-null values of a column" $ do
            let db = [(n, if n == "users" then t{tableRows = [[("id", VInt 1), ("name", VStr "a"), ("age", VNull)]]} else t) | (n, t) <- testDB]
            fmap (map (map snd)) (sqlDb db "SELECT COUNT(age), COUNT(*) FROM users")
                `shouldBe` Right [[VInt 0, VInt 1]]

        it "sums, averages and takes extremes" $ do
            vals "SELECT SUM(age), AVG(age), MIN(age), MAX(age) FROM users"
                `shouldBe` Right [[VInt 72, VFloat 24, VInt 17, VInt 30]]

        it "ignores nulls in the aggregates that skip them" $ do
            let db = [(n, if n == "users" then t{tableRows = [[("id", VInt 1), ("name", VStr "a"), ("age", VNull)], [("id", VInt 2), ("name", VStr "b"), ("age", VInt 4)]]} else t) | (n, t) <- testDB]
            fmap (map (map snd)) (sqlDb db "SELECT SUM(age), AVG(age), MIN(age), MAX(age) FROM users")
                `shouldBe` Right [[VInt 4, VFloat 4, VInt 4, VInt 4]]

        it "groups by a column and counts each group" $ do
            vals "SELECT user_id, COUNT(*) FROM orders GROUP BY user_id ORDER BY user_id"
                `shouldBe` Right [[VInt 1, VInt 2], [VInt 2, VInt 1]]

        it "keeps the group key in the output row" $ do
            fmap (map (map fst)) (sql "SELECT age, COUNT(*) FROM users GROUP BY age ORDER BY age")
                `shouldBe` Right [["age", "COUNT(*)"], ["age", "COUNT(*)"], ["age", "COUNT(*)"]]

        it "computes expressions on top of aggregate results" $ do
            vals "SELECT SUM(age) / 2 FROM users" `shouldBe` Right [[VInt 36]]

        it "uses the same aggregate only once" $ do
            case parseStatement "SELECT SUM(age), SUM(age) + 1 FROM users" of
                Left err -> expectationFailure err
                Right q -> case translate =<< prepare testDB q of
                    Left err -> expectationFailure err
                    Right plan -> case plan of
                        Compute _ (Aggregate _ aggs _) -> length aggs `shouldBe` 1
                        other -> expectationFailure ("unexpected plan: " ++ renderPlan other)

        it "returns one row with null sum for an empty table" $ do
            let empty = [(n, if n == "users" then t{tableRows = []} else t) | (n, t) <- testDB]
            fmap (map (map snd)) (sqlDb empty "SELECT COUNT(*), SUM(age) FROM users")
                `shouldBe` Right [[VInt 0, VNull]]

        it "returns no groups for an empty table when grouping" $ do
            let empty = [(n, if n == "users" then t{tableRows = []} else t) | (n, t) <- testDB]
            sqlDb empty "SELECT age, COUNT(*) FROM users GROUP BY age" `shouldBe` Right []

        it "rejects a bare column that is not grouped" $ do
            sql "SELECT name, COUNT(*) FROM users GROUP BY age"
                `shouldSatisfy` either (isInfixOf "must appear in GROUP BY") (const False)

        it "rejects an aggregate in WHERE" $ do
            sql "SELECT name FROM users WHERE COUNT(*) > 1"
                `shouldSatisfy` either (isInfixOf "aggregate functions are not allowed here") (const False)

        it "rejects nested aggregates" $ do
            sql "SELECT SUM(COUNT(*)) FROM users"
                `shouldSatisfy` either (isInfixOf "nested aggregates") (const False)

        it "rejects SUM on a text column" $ do
            sql "SELECT SUM(name) FROM users"
                `shouldSatisfy` either (isInfixOf "needs a number") (const False)

        it "rejects an unknown GROUP BY column" $ do
            sql "SELECT age, COUNT(*) FROM users GROUP BY nope"
                `shouldSatisfy` either (isInfixOf "unknown column") (const False)

        it "parses GROUP BY and the aggregate calls" $ do
            case parseStatement "SELECT age, COUNT(*), SUM(age) FROM users GROUP BY age" of
                Left err -> expectationFailure err
                Right q -> do
                    selectGroupBy q `shouldBe` ["age"]
                    selectItems q
                        `shouldBe` [ ("age", Col "age")
                                   , ("COUNT(*)", CountAll)
                                   , ("SUM(age)", SumOf (Col "age"))
                                   ]

        it "keeps grouped results identical after optimization" $ do
            let query = "SELECT user_id, COUNT(*) FROM orders GROUP BY user_id ORDER BY user_id"
            case parseStatement query >>= prepare testDB >>= translate of
                Left err -> expectationFailure err
                Right plan -> do
                    evalRelOp testDB plan `shouldBe` Right [[("user_id", VInt 1), ("COUNT(*)", VInt 2)], [("user_id", VInt 2), ("COUNT(*)", VInt 1)]]
                    evalRelOp testDB (optimize testDB plan) `shouldBe` evalRelOp testDB plan

    describe "HAVING and expression ordering" $ do
        -- \| 在固定测试库执行查询
        let sql text = rowsOf (parseStatement text >>= runStatement testDB)
        it "filters groups using aggregates absent from the projection" $ do
            sql "SELECT user_id FROM orders GROUP BY user_id HAVING COUNT(*) > 1 ORDER BY SUM(id) DESC"
                `shouldBe` Right [[("user_id", VInt 1)]]

        it "creates one implicit group, including an empty input" $ do
            sql "SELECT 7 AS n FROM users HAVING COUNT(*) = 3" `shouldBe` Right [[("n", VInt 7)]]
            sql "SELECT COUNT(*) AS n FROM users WHERE id < 0 HAVING COUNT(*) = 0"
                `shouldBe` Right [[("n", VInt 0)]]
            sql "SELECT 7 AS n FROM users WHERE id < 0 HAVING TRUE" `shouldBe` Right [[("n", VInt 7)]]
            sql "SELECT COUNT(*) FROM users HAVING NULL" `shouldBe` Right []
            sql "SELECT COUNT(*) FROM users HAVING FALSE" `shouldBe` Right []

        it "checks grouping, boolean predicates and nested aggregates" $ do
            mapM_
                (\query -> sql query `shouldSatisfy` isLeft)
                [ "SELECT name FROM users HAVING TRUE"
                , "SELECT COUNT(*) FROM users HAVING age > 20"
                , "SELECT COUNT(*) FROM users HAVING 1"
                , "SELECT COUNT(*) FROM users HAVING SUM(COUNT(*)) > 0"
                , "SELECT name FROM users ORDER BY COUNT(*)"
                , "SELECT COUNT(*) AS n FROM users HAVING n > 0"
                ]

        it "rewrites aggregate calls inside IN predicates" $ do
            sql "SELECT user_id FROM orders GROUP BY user_id HAVING COUNT(*) IN (1, 2) ORDER BY COUNT(*) DESC"
                `shouldBe` Right [[("user_id", VInt 1)], [("user_id", VInt 2)]]
            sql "SELECT COUNT(*) AS n FROM users HAVING 3 IN (COUNT(*), SUM(age))"
                `shouldBe` Right [[("n", VInt 3)]]

        it "combines expressions, aliases and output positions" $ do
            sql "SELECT name AS n, age FROM users ORDER BY age - 25, 1 DESC LIMIT 2"
                `shouldBe` Right [[("n", VStr "Bob"), ("age", VInt 17)], [("n", VStr "Alice"), ("age", VInt 25)]]
            sql "SELECT name FROM users ORDER BY length(name), name DESC"
                `shouldBe` Right [[("name", VStr "Bob")], [("name", VStr "Carol")], [("name", VStr "Alice")]]
            sql "SELECT name AS n FROM users ORDER BY n + 1" `shouldSatisfy` isLeft

        it "keeps projection errors deferred until after LIMIT" $ do
            sql "SELECT 1 / (age - 17) AS n FROM users ORDER BY age + 0 DESC LIMIT 1"
                `shouldSatisfy` either (const False) ((== 1) . length)
            sql "SELECT name FROM users ORDER BY 1 / (age - 17) LIMIT 0"
                `shouldBe` Left "division by zero"

        it "sorts DISTINCT only by expressions present in its output" $ do
            sql "SELECT DISTINCT age + 1 AS n FROM users ORDER BY age + 1 DESC LIMIT 1"
                `shouldBe` Right [[("n", VInt 31)]]
            sql "SELECT DISTINCT name FROM users ORDER BY age + 1" `shouldSatisfy` isLeft

        it "expands CTEs inside HAVING and ORDER BY subqueries" $ do
            sql "WITH x AS (SELECT id FROM users) SELECT name FROM users ORDER BY (SELECT MAX(id) FROM x) - age"
                `shouldBe` Right [[("name", VStr "Carol")], [("name", VStr "Alice")], [("name", VStr "Bob")]]
            sql "WITH x AS (SELECT id FROM users) SELECT COUNT(*) AS n FROM users HAVING COUNT(*) = (SELECT COUNT(*) FROM x)"
                `shouldBe` Right [[("n", VInt 3)]]

        it "binds correlated HAVING and ordering to their enclosing rows" $ do
            sql "SELECT u.id FROM users u WHERE EXISTS (SELECT COUNT(*) FROM orders o HAVING COUNT(*) >= u.id) ORDER BY u.id"
                `shouldBe` Right [[("u.id", VInt 1)], [("u.id", VInt 2)], [("u.id", VInt 3)]]
            sql "SELECT u.name FROM users u ORDER BY (SELECT COUNT(*) FROM orders o WHERE o.user_id = u.id) DESC, u.name"
                `shouldBe` Right [[("u.name", VStr "Alice")], [("u.name", VStr "Bob")], [("u.name", VStr "Carol")]]

        it "preserves semantics through optimizer rewrites" $ do
            mapM_
                sameResultAsUnoptimized
                [ "SELECT user_id FROM orders GROUP BY user_id HAVING COUNT(*) > 1 ORDER BY SUM(id) + 1 LIMIT 1"
                , "SELECT name FROM users ORDER BY age + 1 DESC, name LIMIT 2"
                , "SELECT DISTINCT age + 1 FROM users ORDER BY age + 1"
                ]

        it "executes grouped HAVING and expression sorting through storage IPC" $
            withTestDatabase $ do
                ipcSql "CREATE TABLE grouped (agg1 int, amount int)" `shouldReturn` Right []
                ipcSql "INSERT INTO grouped (agg1, amount) VALUES (1, 10), (1, 20), (2, 5)" `shouldReturn` Right []
                ipcSql "SELECT agg1, SUM(amount) AS total FROM grouped GROUP BY agg1 HAVING SUM(amount) > 5 ORDER BY SUM(amount) + agg1 DESC LIMIT 1"
                    `shouldReturn` Right [[("agg1", VInt 1), ("total", VInt 30)]]

    describe "ChuSQL end-to-end" $ do
        it "parses and executes a complex query" $ do
            rowsOf
                ( parseStatement "SELECT name FROM users WHERE age < 18 OR age > 28"
                    >>= runStatement testDB
                )
                `shouldBe` Right
                    [ [("name", VStr "Bob")]
                    , [("name", VStr "Carol")]
                    ]

        it "WHERE ORDER BY LIMIT end-to-end" $ do
            rowsOf (parseStatement "SELECT name FROM users WHERE age > 15 ORDER BY age DESC LIMIT 1" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("name", VStr "Carol")]
                    ]

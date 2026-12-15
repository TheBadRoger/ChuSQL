module OptimizerSpec (spec) where

import ChuSQL.Core.Engine (rowsOf, runStatement)
import ChuSQL.Core.Engine.Algebra.Cost (pointRows, rangeRows, selectivityOf)
import ChuSQL.Core.Engine.Algebra.Eval (evalRelOp)
import ChuSQL.Core.Engine.Algebra.JoinOrder (reorderJoins)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..), renderPlan)
import ChuSQL.Core.Engine.Algebra.Optimize (optimize, pushProject)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Runtime.Relation (bindOptimizedRelOp, bindRelOpIdentities)
import ChuSQL.Core.Engine.Semantic (prepare)
import ChuSQL.Core.Engine.Storage (MonadStorage (..))
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (..))
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Control.Applicative ((<|>))
import Data.Maybe (isJust)
import Test.Hspec
import TestDatabase

-- 优化器改写、代价估计与执行计划。

-- | 运行优化器改写、代价估计与执行计划测试
spec :: Spec
spec = do
    describe "ChuSQL.Core.Engine.Algebra.Cost (直方图)" $ do
        it "builds a 16-bucket histogram from the numeric values" $ do
            let hist = histogramOf [VInt n | n <- [0 .. 99]]
            fmap histLow hist `shouldBe` Just 0
            fmap histHigh hist `shouldBe` Just 99
            fmap (length . histBuckets) hist `shouldBe` Just 16
            fmap (sum . histBuckets) hist `shouldBe` Just 100
            -- 非数值与 NULL 不参与；只有一个值都落第 0 桶
            histogramOf [VStr "a", VNull] `shouldBe` Nothing
            histogramOf [VInt 5, VNull, VStr "a"] `shouldBe` Just (Histogram 5 5 (1 : replicate 15 0))

        it "distinguishes hot, rare and absent keys without counting NULL rows" $ do
            let hist = Histogram 0 1 (900 : replicate 14 0 ++ [10])
                meta = TableMeta 1000 [("k", 2, False)] [("k", hist)] ["k"]
            map (pointRows meta "k" . VInt) [0, 1, 2] `shouldBe` [900, 10, 0]
            pointRows meta{metaHistograms = []} "k" (VInt 0) `shouldBe` 500

        it "estimates a range from the histogram buckets" $ do
            let hist = Histogram 0 1600 (replicate 16 100)
                meta = TableMeta 1600 [] [("id", hist)] ["id"]
                plain = TableMeta 1600 [] [] []
            rangeRows meta "id" (Just (VInt 0, True)) (Just (VInt 100, True)) `shouldBe` 100
            rangeRows meta "id" Nothing Nothing `shouldBe` 1600
            selectivityOf meta "id" (Just (VInt 0, True)) (Just (VInt 100, True)) `shouldBe` Just 0.0625
            -- 没有直方图退回四分之一
            rangeRows plain "id" Nothing Nothing `shouldBe` 400
            selectivityOf plain "id" Nothing Nothing `shouldBe` Nothing

        it "uses the histogram to reject a range that would scan most rows" $ do
            let buckets = replicate 8 63 ++ replicate 8 62
                withHist = TableMeta 1000 [("id", 1000, False)] [("id", Histogram 0 1600 buckets)] ["id"]
                plain = TableMeta 1000 [("id", 1000, False)] [] ["id"]
                dbWith m = [("users", Table "users" [("id", TInt), ("name", TStr)] [] (Just m) Nothing Nothing)]
                narrow = Filter (And (GtE (Col "id") (LitInt 10)) (LtE (Col "id") (LitInt 20))) (Scan Nothing "users" Nothing)
                wide = Filter (Gt (Col "id") (LitInt 0)) (Scan Nothing "users" Nothing)
            -- 直方图说这个窄范围只命中十几行：改写
            optimize (dbWith withHist) narrow
                `shouldBe` Range Nothing "users" "id" (Just (VInt 10, True)) (Just (VInt 20, True))
            -- 直方图说这条范围覆盖全表：索引不比全表扫便宜，不改写
            optimize (dbWith withHist) wide `shouldBe` wide
            -- 没有直方图按四分之一算，仍然改写
            optimize (dbWith plain) wide
                `shouldBe` Range Nothing "users" "id" (Just (VInt 0, False)) Nothing

    describe "ChuSQL.Core.Engine.Algebra.Optimize" $ do
        it "keeps single-table WHERE results identical" $ do
            sameResultAsUnoptimized "SELECT name FROM users WHERE age > 18"

        it "keeps JOIN with WHERE results identical" $ do
            sameResultAsUnoptimized "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 20"

        it "keeps a JOIN without an equi key (nested loop path) results identical" $ do
            sameResultAsUnoptimized "SELECT u.name, o.product FROM users u JOIN orders o ON u.id > o.user_id"

        it "keeps JOIN with WHERE, ORDER BY and LIMIT results identical" $ do
            sameResultAsUnoptimized "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 15 ORDER BY o.product DESC LIMIT 2"

        it "pushes a single-side predicate into the left side of a JOIN" $ do
            case parseStatement "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 20" of
                Left err -> expectationFailure err
                Right q ->
                    case translate q of
                        Left err -> expectationFailure err
                        Right relOp ->
                            filterPushedIntoLeft (optimize testDB relOp) `shouldBe` True

        it "removes a redundant SELECT * projection" $ do
            case parseStatement "SELECT * FROM users" of
                Left err -> expectationFailure err
                Right q ->
                    case translate q of
                        Left err -> expectationFailure err
                        Right relOp ->
                            optimize testDB relOp `shouldBe` Scan Nothing "users" Nothing

        it "does not push a filter through LIMIT" $ do
            let cond = Gt (Col "age") (LitInt 18)
                relOp = Filter cond (Limit 2 (Scan Nothing "users" Nothing))
            optimize testDB relOp `shouldBe` relOp

        it "projects derived outputs without dropping expression errors" $ do
            let original = Project ["d.name"] (Derived Automatic (Just "d") (Compute [("name", Col "name"), ("bad", Div (LitInt 1) (LitInt 0))] (Scan Nothing "users" Nothing)))
            evalRelOp testDB (optimize testDB original) `shouldBe` evalRelOp testDB original
            evalRelOp testDB original `shouldBe` Left "division by zero"
            sameResultAsUnoptimized "SELECT d.name FROM (SELECT name, age FROM users) d WHERE d.age > 20 ORDER BY d.name"

        it "supplies memory schema statistics without exposing rows" $ do
            case runMemoryStorage schema testDB of
                Left err -> expectationFailure err
                Right (Left err, _) -> expectationFailure err
                Right (Right structures, _) -> do
                    map (tableRows . snd) structures `shouldBe` [[], []]
                    fmap (fmap metaRowCount . tableMeta) (lookup "users" structures) `shouldBe` Just (Just 3)

        it "uses derived schema estimates for safe join reordering" $ do
            let query = "SELECT d.name FROM (SELECT id, name FROM a) d JOIN b ON d.id = b.a_id JOIN c ON b.id = c.b_id ORDER BY d.name"
            case parseStatement query >>= prepare chainDB >>= translate of
                Left err -> expectationFailure err
                Right original -> do
                    let optimized = optimize chainDB original
                    planTables optimized `shouldBe` ["b", "c", "a"]
                    evalRelOp chainDB optimized `shouldBe` evalRelOp chainDB original

        it "is idempotent after reaching a fixed point" $ do
            case parseStatement "SELECT u.name, o.product FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 20" of
                Left err -> expectationFailure err
                Right q ->
                    case translate q of
                        Left err -> expectationFailure err
                        Right relOp ->
                            optimize testDB (optimize testDB relOp) `shouldBe` optimize testDB relOp

        it "folds a constant-false predicate into LitBool False" $ do
            fmap firstFilterCond (optimizedPlan "SELECT name FROM users WHERE 1 > 2")
                `shouldBe` Right (Just (LitBool False))

        it "picks the index only when the statistics make it cheaper" $ do
            let stat rows distinct =
                    TableMeta rows [(c, d, False) | (c, d) <- distinct] []
                dbWith m = [("users", Table "users" [("id", TInt), ("name", TStr)] [] (Just m) Nothing Nothing)]
                unknown = [("users", Table "users" [("id", TInt), ("name", TStr)] [] Nothing Nothing Nothing)]
                point = Filter (Eq (Col "id") (LitInt 1)) (Scan Nothing "users" Nothing)
                range = Filter (Gt (Col "id") (LitInt 5)) (Scan Nothing "users" Nothing)
            -- 索引在、点查命中一行：改写
            optimize (dbWith (stat 10000 [("id", 10000)] ["id"])) point
                `shouldBe` Lookup Nothing "users" "id" (VInt 1)
            -- 拿不到统计：保持原有改写行为
            optimize unknown point `shouldBe` Lookup Nothing "users" "id" (VInt 1)
            -- 没有索引：不改写，省掉一次白跑的存储层查询
            optimize (dbWith (stat 10000 [("id", 10000)] [])) point `shouldBe` point
            -- 有索引但整列一个值：点查等于全表，全表扫更便宜
            optimize (dbWith (stat 10000 [("name", 1)] ["name"])) (Filter (Eq (Col "name") (LitStr "a")) (Scan Nothing "users" Nothing))
                `shouldBe` Filter (Eq (Col "name") (LitStr "a")) (Scan Nothing "users" Nothing)
            -- 范围扫描同理
            optimize (dbWith (stat 10000 [("id", 10000)] ["id"])) range
                `shouldBe` Range Nothing "users" "id" (Just (VInt 5, False)) Nothing
            optimize (dbWith (stat 10000 [("id", 10000)] [])) range `shouldBe` range

        it "reorders an inner join chain only when the statistics say it is cheaper" $ do
            let sql =
                    "SELECT a.name FROM a JOIN b ON a.id = b.a_id JOIN c ON b.id = c.b_id ORDER BY a.name"
                unordered = "SELECT a.name FROM a JOIN b ON a.id = b.a_id JOIN c ON b.id = c.b_id"
            -- 统计说先接最小的 c 更省：文本顺序 a / b / c 换成一个更便宜的顺序
            fmap planTables (optimizedPlanIn chainDB sql) `shouldBe` Right ["b", "c", "a"]
            -- 拿不到统计：保持文本顺序
            fmap planTables (optimizedPlanIn chainDBWithoutStats sql) `shouldBe` Right ["a", "b", "c"]
            -- 行序可观察（没有 ORDER BY）：不动顺序
            fmap planTables (optimizedPlanIn chainDB unordered) `shouldBe` Right ["a", "b", "c"]
            let ties = "SELECT a.id, b.id FROM a JOIN b ON a.id = b.a_id JOIN c ON b.id = c.b_id ORDER BY a.id"
            fmap planTables (optimizedPlanIn chainDB ties) `shouldBe` Right ["a", "b", "c"]

        it "joins the smaller filtered input first when a key is skewed" $ do
            let hist = Histogram 0 1 (900 : replicate 14 0 ++ [10])
                userStats = TableMeta 1000 [("id", 1000, False), ("age", 2, False)] [("age", hist)] []
                orderStats = TableMeta 1000 [("user_id", 1000, False), ("id", 1000, False)] [] []
                db = [("users", users{tableMeta = Just userStats}), ("orders", orders{tableMeta = Just orderStats})]
                -- | 热门值应先连接右侧，稀有值应保留左侧
                order key = fmap planTables (optimizedPlanIn db ("SELECT a.id FROM users a JOIN orders b ON a.id = b.user_id JOIN users c ON b.id = c.id WHERE a.age = " ++ key ++ " AND c.id <= 250 ORDER BY a.id"))
            order "0" `shouldBe` Right ["orders", "users", "users"]
            order "1" `shouldBe` Right ["users", "orders", "users"]

        it "keeps an inner join chain result identical when it reorders it" $ do
            let sql =
                    "SELECT a.name FROM a JOIN b ON a.id = b.a_id JOIN c ON b.id = c.b_id ORDER BY a.name"
            case parseStatement sql >>= prepare chainDB of
                Left err -> expectationFailure err
                Right q -> case translate q of
                    Left err -> expectationFailure err
                    Right relOp -> evalRelOp chainDB (optimize chainDB relOp) `shouldBe` evalRelOp chainDB relOp

        it "preserves bound identities while the shared pipeline still reorders unbound joins" $ do
            let source = "SELECT a.name FROM a JOIN b ON a.id = b.a_id JOIN c ON b.id = c.b_id ORDER BY a.name"
            case parseStatement source >>= prepare chainDB >>= translate of
                Left err -> expectationFailure err
                Right plan -> do
                    case bindRelOpIdentities chainDB [] plan of
                        Left err -> expectationFailure err
                        Right identified -> do
                            optimize chainDB identified `shouldBe` identified
                            reorderJoins chainDB identified `shouldBe` identified
                            pushProject chainDB ["a.name"] identified `shouldBe` identified
                    fmap planTables (bindOptimizedRelOp chainDB [] plan) `shouldBe` Right ["b", "c", "a"]
                    (bindOptimizedRelOp chainDB [] plan >>= evalRelOp chainDB) `shouldBe` evalRelOp chainDB plan

        it "removes a filter whose predicate folds to true" $ do
            fmap anyFilter (optimizedPlan "SELECT name FROM users WHERE 1 = 1")
                `shouldBe` Right False

        it "removes a constant-true filter sitting above a join" $ do
            fmap anyFilter (optimizedPlan "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id WHERE 1 = 1")
                `shouldBe` Right False

        it "leaves an expression predicate as a filter" $ do
            fmap firstFilterCond (optimizedPlan "SELECT name FROM users WHERE age + 1 > 18")
                `shouldBe` Right (Just (Gt (Add (Col "age") (LitInt 1)) (LitInt 18)))

        it "folds the constant part of a predicate that cannot fold as a whole" $ do
            fmap firstFilterCond (optimizedPlan "SELECT name FROM users WHERE age > 18 AND 1 = 1")
                `shouldBe` Right (Just (And (Gt (Col "age") (LitInt 18)) (LitBool True)))

        it "keeps a constant predicate that fails to evaluate" $ do
            fmap firstFilterCond (optimizedPlan "SELECT name FROM users WHERE 'abc' > 1")
                `shouldBe` Right (Just (Gt (LitStr "abc") (LitInt 1)))

        it "returns no rows for a constant-false predicate" $ do
            rowsOf (parseStatement "SELECT name FROM users WHERE 1 > 2" >>= runStatement testDB)
                `shouldBe` Right []

        it "returns every row for a constant-true predicate" $ do
            rowsOf (parseStatement "SELECT name FROM users WHERE 1 = 1" >>= runStatement testDB)
                `shouldBe` Right
                    [ [("name", VStr "Alice")]
                    , [("name", VStr "Bob")]
                    , [("name", VStr "Carol")]
                    ]

        it "keeps both sides of a join" $ do
            let plan =
                    Project
                        ["u.name"]
                        ( Join
                            InnerJoin
                            (Scan (Just "u") "users" Nothing)
                            (Scan (Just "o") "orders" Nothing)
                            (Eq (Col "u.id") (Col "o.user_id"))
                        )
            stripProjects (pushProject testDB ["*"] plan) `shouldBe` stripProjects plan

        it "keeps nested projections in place" $ do
            let plan = Project ["name"] (Project ["name", "age"] (Scan Nothing "users" Nothing))
            stripProjects (pushProject testDB ["*"] plan) `shouldBe` stripProjects plan

        it "keeps the whole spine of a full pipeline" $ do
            let plan =
                    Project
                        ["name"]
                        ( Limit
                            2
                            ( Sort
                                [("age", Desc)]
                                (Filter (Gt (Col "age") (LitInt 18)) (Scan Nothing "users" Nothing))
                            )
                        )
            stripProjects (pushProject testDB ["*"] plan) `shouldBe` stripProjects plan

        it "merges two predicates pushed into the same side into one filter" $ do
            fmap leftSideFilters (optimizedPlan "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id WHERE u.age > 20 AND u.name = 'Alice'")
                `shouldBe` Right (Just 1)

        it "pushes projection into a single-table scan as one layer" $ do
            optimizedPlan "SELECT name FROM users"
                `shouldBe` Right (Project ["name"] (Scan Nothing "users" (Just ["name"])))

        it "carries required columns in the scan plan" $ do
            fmap renderPlan (optimizedPlan "SELECT name FROM users")
                `shouldBe` Right "Project [\"name\"]\n  Scan Nothing \"users\" columns=[\"name\"]"

        it "preserves row count when an expression needs no columns" $ do
            sameResultAsUnoptimized "SELECT 1 FROM users"

        it "preserves duplicate projection labels and ordering dependencies" $ do
            sameResultAsUnoptimized "SELECT name, name FROM users ORDER BY age DESC LIMIT 2"

        it "does not prune anything when every column is taken" $ do
            fmap joinSideCols (projectedPlan "SELECT * FROM users u JOIN orders o ON u.id = o.user_id")
                `shouldBe` Right (Nothing, Nothing)

        it "activates projection pushdown inside optimize" $ do
            fmap joinSideCols (optimizedPlan "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id")
                `shouldBe` Right (Just ["u.name", "u.id"], Just ["o.user_id"])

        it "keeps projection with ORDER BY and LIMIT results identical" $ do
            sameResultAsUnoptimized "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id ORDER BY o.product DESC LIMIT 2"

        it "binds an indexed join key once and preserves repeated output columns" $ do
            let sql = "SELECT u.id, u.id FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE u.id <= 3 ORDER BY u.age"
                result = parseStatement sql >>= prepare testDB >>= translate >>= bindOptimizedRelOp testDB [] >>= evalRelOp testDB
            fmap (map (map snd)) result `shouldBe` Right [[VInt i, VInt i] | i <- [2, 1, 1, 3]]
            sameResultAsUnoptimized "SELECT u.id FROM users u LEFT JOIN orders o ON u.id = o.user_id WHERE u.id = 1"

        it "returns projected columns in the order the SELECT list asks for" $ do
            rowsOf (parseStatement "SELECT age, name FROM users WHERE id = 1" >>= runStatement testDB)
                `shouldBe` Right [[("age", VInt 25), ("name", VStr "Alice")]]
            rowsOf (parseStatement "SELECT u.age, u.name FROM users u WHERE u.id = 1" >>= runStatement testDB)
                `shouldBe` Right [[("u.age", VInt 25), ("u.name", VStr "Alice")]]
            rowsOf (parseStatement "SELECT * FROM orders WHERE id = 1" >>= runStatement testDB)
                `shouldBe` Right [[("id", VInt 1), ("user_id", VInt 1), ("product", VStr "Book")]]
        it "rewrites Filter id = k into Lookup" $ do
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE id = 2")
                `shouldBe` Right (Lookup Nothing "users" "id" (VInt 2))
        it "keeps Lookup result identical to unoptimized" $ do
            sameResultAsUnoptimized "SELECT name FROM users WHERE id = 2"

        it "rewrites an equality on any column into Lookup" $ do
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE age = 25")
                `shouldBe` Right (Lookup Nothing "users" "age" (VInt 25))

        it "rewrites a string equality into Lookup too" $ do
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE name = 'Alice'")
                `shouldBe` Right (Lookup Nothing "users" "name" (VStr "Alice"))
            sameResultAsUnoptimized "SELECT name FROM users WHERE name = 'Alice'"

        it "rewrites a one-sided range into Range" $ do
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE age > 20")
                `shouldBe` Right (Range Nothing "users" "age" (Just (VInt 20, False)) Nothing)
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE age < 20")
                `shouldBe` Right (Range Nothing "users" "age" Nothing (Just (VInt 20, False)))
            sameResultAsUnoptimized "SELECT name FROM users WHERE age > 20"

        it "rewrites a two-sided range into Range" $ do
            fmap planRoot (optimizedPlan "SELECT name FROM users WHERE age > 20 AND age < 30")
                `shouldBe` Right (Range Nothing "users" "age" (Just (VInt 20, False)) (Just (VInt 30, False)))
            sameResultAsUnoptimized "SELECT name FROM users WHERE age > 20 AND age < 30"

        it "keeps a range on two different columns as a filter" $ do
            fmap anyFilter (optimizedPlan "SELECT name FROM users WHERE age > 20 AND id < 3")
                `shouldBe` Right True

        it "returns the row for an aliased point lookup" $ do
            rowsOf (parseStatement "SELECT u.name FROM users u WHERE u.id = 1" >>= runStatement testDB)
                `shouldBe` Right [[("u.name", VStr "Alice")]]

    describe "ChuSQL.Core.Engine.Algebra.Op" $ do
        it "renders a plan as indented text" $ do
            case parseStatement "SELECT name FROM users WHERE age > 18" >>= translate of
                Left err -> expectationFailure err
                Right plan ->
                    renderPlan plan
                        `shouldBe` "Project [\"name\"]\n  Filter Gt (Col \"age\") (LitInt 18)\n    Scan Nothing \"users\""

        it "renders a join plan with indentation" $ do
            case parseStatement "SELECT u.name FROM users u JOIN orders o ON u.id = o.user_id" >>= translate of
                Left err -> expectationFailure err
                Right plan ->
                    lines (renderPlan plan)
                        `shouldBe` [ "Project [\"u.name\"]"
                                   , "  Join on Eq (Col \"u.id\") (Col \"o.user_id\")"
                                   , "    Scan Just \"u\" \"users\""
                                   , "    Scan Just \"o\" \"orders\""
                                   ]

-- | 连接链测试表 a：6 行，id 各不相同
chainA :: Table
chainA =
    Table
        { tableSchemaVersion = Nothing
        , tableIdentity = Nothing
        , tableName = "a"
        , tableCols = [("id", TInt), ("name", TStr)]
        , tableRows = [[("id", VInt n), ("name", VStr ("a" ++ show n))] | n <- [1 .. 6]]
        , tableMeta = Just (TableMeta 6 [("id", 6, False)] [] ["id"])
        }

-- | 连接链测试表 b：4 行，a_id 各不相同
chainB :: Table
chainB =
    Table
        { tableSchemaVersion = Nothing
        , tableIdentity = Nothing
        , tableName = "b"
        , tableCols = [("id", TInt), ("a_id", TInt)]
        , tableRows = [[("id", VInt n), ("a_id", VInt n)] | n <- [1 .. 4]]
        , tableMeta = Just (TableMeta 4 [("id", 4, False), ("a_id", 4, False)] [] ["id"])
        }

-- | 连接链测试表 c：2 行，b_id 各不相同
chainC :: Table
chainC =
    Table
        { tableSchemaVersion = Nothing
        , tableIdentity = Nothing
        , tableName = "c"
        , tableCols = [("id", TInt), ("b_id", TInt)]
        , tableRows = [[("id", VInt n), ("b_id", VInt n)] | n <- [1, 2]]
        , tableMeta = Just (TableMeta 2 [("id", 2, False), ("b_id", 2, False)] [] ["id"])
        }

-- | 三张表组成的连接链测试库
chainDB :: Database
chainDB = [("a", chainA), ("b", chainB), ("c", chainC)]

-- | 同一个连接链测试库，但没有统计
chainDBWithoutStats :: Database
chainDBWithoutStats = [(n, t{tableMeta = Nothing}) | (n, t) <- chainDB]

-- | 判断谓词是否下推到 Join 左子树
filterPushedIntoLeft :: RelOp -> Bool
filterPushedIntoLeft (Project _ (Join _ l _ _)) = pushedIntoLeft l
filterPushedIntoLeft _ = False

-- | 左侧子树里出现了下推下来的谓词（点查 / 范围 / 过滤）
pushedIntoLeft :: RelOp -> Bool
pushedIntoLeft (Filter _ _) = True
pushedIntoLeft (Range{}) = True
pushedIntoLeft (Project _ x) = pushedIntoLeft x
pushedIntoLeft _ = False

-- | 解析并优化 SQL，返回计划
optimizedPlan :: String -> Either String RelOp
optimizedPlan = optimizedPlanIn testDB

-- | 在给定库上解析并优化 SQL，返回计划
optimizedPlanIn :: Database -> String -> Either String RelOp
optimizedPlanIn db sql = do
    q <- parseStatement sql
    optimize db <$> translate q

-- | 计划里出现的表名（先序）
planTables :: RelOp -> [String]
planTables op = case op of
    Scan _ t _ -> [t]
    Lookup _ t _ _ -> [t]
    Range _ t _ _ _ -> [t]
    Filter _ x -> planTables x
    Project _ x -> planTables x
    Compute _ x -> planTables x
    Aggregate _ _ x -> planTables x
    BoundAggregate _ _ x -> planTables x
    Distinct x -> planTables x
    Sort _ x -> planTables x
    BoundSort _ x -> planTables x
    Limit _ x -> planTables x
    Join _ l r _ -> planTables l ++ planTables r
    SemiJoin _ _ _ l r _ -> planTables l ++ planTables r
    Derived _ _ x -> planTables x
    Unit -> []

-- | 取计划里第一个过滤条件
firstFilterCond :: RelOp -> Maybe Expr
firstFilterCond (Filter p _) = Just p
firstFilterCond (Project _ x) = firstFilterCond x
firstFilterCond (Compute _ x) = firstFilterCond x
firstFilterCond (Aggregate _ _ x) = firstFilterCond x
firstFilterCond (BoundAggregate _ _ x) = firstFilterCond x
firstFilterCond (SemiJoin _ _ _ l r _) = firstFilterCond l <|> firstFilterCond r
firstFilterCond Unit = Nothing
firstFilterCond (Distinct x) = firstFilterCond x
firstFilterCond (Sort _ x) = firstFilterCond x
firstFilterCond (BoundSort _ x) = firstFilterCond x
firstFilterCond (Limit _ x) = firstFilterCond x
firstFilterCond (Join _ l r _) = firstFilterCond l <|> firstFilterCond r
firstFilterCond (Scan{}) = Nothing
firstFilterCond (Lookup{}) = Nothing
firstFilterCond (Range{}) = Nothing
firstFilterCond (Derived _ _ x) = firstFilterCond x

-- | 判断计划里是否还有过滤节点
anyFilter :: RelOp -> Bool
anyFilter = isJust . firstFilterCond

-- | 去掉计划里的投影节点
stripProjects :: RelOp -> RelOp
stripProjects (Project _ x) = stripProjects x
stripProjects (Compute items x) = Compute items (stripProjects x)
stripProjects (Aggregate keys aggs x) = Aggregate keys aggs (stripProjects x)
stripProjects (BoundAggregate keys aggs x) = BoundAggregate keys aggs (stripProjects x)
stripProjects Unit = Unit
stripProjects (Filter p x) = Filter p (stripProjects x)
stripProjects (Distinct x) = Distinct (stripProjects x)
stripProjects (Sort ordering x) = Sort ordering (stripProjects x)
stripProjects (BoundSort ordering x) = BoundSort ordering (stripProjects x)
stripProjects (Limit n x) = Limit n (stripProjects x)
stripProjects (Join k l r c) = Join k (stripProjects l) (stripProjects r) c
stripProjects (Scan a t _) = Scan a t Nothing
stripProjects (Lookup a t c k) = Lookup a t c k
stripProjects (Range a t c lo hi) = Range a t c lo hi
stripProjects (SemiJoin k a b l r sub) = SemiJoin k a b (stripProjects l) (stripProjects r) sub
stripProjects (Derived mode a x) = Derived mode a (stripProjects x)

-- | 解析并做投影下推，返回计划
projectedPlan :: String -> Either String RelOp
projectedPlan sql = do
    q <- parseStatement sql
    plan <- translate q
    Right (pushProject testDB ["*"] plan)

-- | 取节点输出的列名
sideCols :: RelOp -> Maybe [String]
sideCols (Project cols _) = Just cols
sideCols (Scan a _ cols) = fmap (map (qualify a)) cols
sideCols _ = Nothing

-- | 取 Join 左右两侧的输出列名
joinSideCols :: RelOp -> (Maybe [String], Maybe [String])
joinSideCols (Project _ (Join _ l r _)) = (sideCols l, sideCols r)
joinSideCols _ = (Nothing, Nothing)

-- | 数左子树里过滤节点的个数
countFilters :: RelOp -> Int
countFilters (Filter _ x) = 1 + countFilters x
countFilters _ = 0

-- | 取 Join 左侧过滤节点数
leftSideFilters :: RelOp -> Maybe Int
leftSideFilters (Project _ (Join _ l _ _)) = Just (countFilters l)
leftSideFilters _ = Nothing

-- | 去掉外层投影，返回真正的根节点
planRoot :: RelOp -> RelOp
planRoot (Project _ x) = planRoot x
planRoot x = x

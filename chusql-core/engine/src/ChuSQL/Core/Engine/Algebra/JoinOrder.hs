module ChuSQL.Core.Engine.Algebra.JoinOrder (reorderJoins) where

import ChuSQL.Core.Engine.Algebra.Columns (columnsWithin, resolveColumnIdentity)
import ChuSQL.Core.Engine.Algebra.Cost (pointRows, rangeRows, selectivityOf, tableMetaOf)
import ChuSQL.Core.Engine.Algebra.Expr (colsInExpr, hasDivision, hasSubquery)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..), hasBoundPlanColumns, relOpLayout)
import ChuSQL.Core.Engine.Syntax.AST (ColumnId, Expr (..), JoinKind (..))
import ChuSQL.Core.Model
import Data.List (partition)
import Data.Maybe (fromMaybe)

-- 内连接链顺序优化：按统计估算中间结果，只在行序不可观察处重排。

-- | 重排入口：顶层行序可观察
reorderJoins :: Database -> RelOp -> RelOp
reorderJoins db op
    | hasBoundPlanColumns op = op
    | otherwise = pass db False op

-- | 往下带“行序是否不可观察”，可观察时不动内连接
pass :: Database -> Bool -> RelOp -> RelOp
pass db free (Distinct x) = Distinct (pass db free x)
pass db _ (Sort spec x) = Sort spec (pass db False x)
pass db _ (Limit n x) = Limit n (pass db False x)
pass db _ (Aggregate keys aggs x) = Aggregate keys aggs (pass db False x)
pass db _ (Project cols x) = Project cols (ordered db cols x)
pass db _ (Compute items x)
    | Just cols <- traverse direct items = Compute items (ordered db cols x)
  where
    -- | 仅接受不改变值的列投影
    direct (_, Col name) = Just name
    direct _ = Nothing
pass db _ (Compute items x) = Compute items (pass db False x)
pass db free (Filter p x) = Filter p (pass db (free && not (hasDivision p || hasSubquery p)) x)
pass db _ (Derived mode a x) = Derived mode a (pass db False x)
pass db free (SemiJoin kind left right l r query) = SemiJoin kind left right (pass db free l) (pass db False r) query
pass db free (Join kind l r c)
    | free
    , Just (leaves, conds) <- innerChain (Join kind l r c)
    , Just order <- cheaperOrder db leaves conds =
        rebuildChain db (map (pass db free) order) conds
    | otherwise = Join kind (pass db False l) (pass db False r) c
pass _ _ op = op

-- | 同值排序仍可观察到未参与排序的输出列
ordered :: Database -> [String] -> RelOp -> RelOp
ordered db cols (Limit n x) = Limit n (ordered db cols x)
ordered db cols (Sort spec x) = Sort spec (pass db (all (`elem` map fst spec) cols) x)
ordered db _ x = pass db False x

-- | 把内连接链拆成叶子与条件，遇到外连接就放弃
innerChain :: RelOp -> Maybe ([RelOp], [Expr])
innerChain (Join InnerJoin l r c) = do
    (ls, lcs) <- innerChain l
    (rs, rcs) <- innerChain r
    pure (ls ++ rs, lcs ++ rcs ++ [c])
innerChain (Join{}) = Nothing
innerChain op = Just ([op], [])

-- | 叶子算子的估算行数，拿不到统计就是 Nothing
leafRows :: Database -> RelOp -> Maybe Int
leafRows db op = case op of
    Scan _ t _ -> rowCountOf db t
    Lookup _ t c value -> (\m -> pointRows m c value) <$> tableMetaOf db t
    Range _ t c lo hi -> (\m -> rangeRows m c lo hi) <$> tableMetaOf db t
    Filter p x | not (hasDivision p || hasSubquery p) -> scaleRows db p x <$> leafRows db x
    Project _ x -> leafRows db x
    Compute items x | all (\(_, e) -> not (hasDivision e || hasSubquery e)) items -> leafRows db x
    Sort _ x -> leafRows db x
    Limit n x -> min (max 0 n) <$> leafRows db x
    Derived _ _ x -> leafRows db x
    Unit -> Just 1
    _ -> Nothing

-- | 表统计里的行数
rowCountOf :: Database -> String -> Maybe Int
rowCountOf db t = metaRowCount <$> tableMetaOf db t

-- | 按列统计估算过滤后行数
scaleRows :: Database -> Expr -> RelOp -> Int -> Int
scaleRows _ _ _ 0 = 0
scaleRows db p x rows = case p of
    Eq (Col k) (LitInt v)
        | Just (alias, t) <- leafSource x
        , Right (_, key) <- resolveColumnIdentity (relOpLayout db [] x) k
        , Just meta <- tableMetaOf db t -> min rows (pointRows meta (unqualify alias key) (VInt v))
    Eq (Col k) _ -> case distinctOf db x k of
        Just d | d > 1 -> max 1 (rows `div` d)
        _ -> quarter
    Gt (Col k) (LitInt v) -> pick k (Just (VInt v, False)) Nothing
    Gt (Col k) (LitStr v) -> pick k (Just (VStr v, False)) Nothing
    GtE (Col k) (LitInt v) -> pick k (Just (VInt v, True)) Nothing
    GtE (Col k) (LitStr v) -> pick k (Just (VStr v, True)) Nothing
    Lt (Col k) (LitInt v) -> pick k Nothing (Just (VInt v, False))
    Lt (Col k) (LitStr v) -> pick k Nothing (Just (VStr v, False))
    LtE (Col k) (LitInt v) -> pick k Nothing (Just (VInt v, True))
    LtE (Col k) (LitStr v) -> pick k Nothing (Just (VStr v, True))
    And a b -> max 1 (min (scaleRows db a x rows) (scaleRows db b x rows))
    _ -> quarter
  where
    quarter = max 1 (rows `div` 4)
    pick k lo hi = case leafSource x of
        Just (alias, t)
            | Just m <- tableMetaOf db t
            , Right (_, key) <- resolveColumnIdentity (relOpLayout db [] x) k
            , Just s <- selectivityOf m (unqualify alias key) lo hi ->
                max 1 (round (fromIntegral rows * s))
        _ -> quarter

-- | 叶子对应的别名与表名
leafSource :: RelOp -> Maybe (Maybe String, String)
leafSource (Scan a t _) = Just (a, t)
leafSource (Lookup a t _ _) = Just (a, t)
leafSource (Range a t _ _ _) = Just (a, t)
leafSource (Filter _ x) = leafSource x
leafSource (Project _ x) = leafSource x
leafSource _ = Nothing

-- | 某列在叶子统计里的不同值数
distinctOf :: Database -> RelOp -> String -> Maybe Int
distinctOf db leaf col = do
    (_, key) <- either (const Nothing) Just (resolveColumnIdentity (relOpLayout db [] leaf) col)
    (alias, t) <- leafSource leaf
    m <- tableMetaOf db t
    lookup (unqualify alias key) [(c, n) | (c, n, _) <- metaDistinct m]

-- | 若干叶子里某列最大的不同值数
distinctOn :: Database -> [RelOp] -> String -> Maybe Int
distinctOn db leaves col = case [d | leaf <- leaves, Just d <- [distinctOf db leaf col]] of
    [] -> Nothing
    ds -> Just (maximum ds)

-- | 两侧等值键里较大的不同值数
keyDistinct :: Database -> [RelOp] -> RelOp -> [Expr] -> Maybe Int
keyDistinct db have x conds = case [v | Eq (Col a) (Col b) <- conds, Just v <- [pair a b]] of
    (v : _) -> Just v
    [] -> Nothing
  where
    layouts = joinLayouts db (have ++ [x])
    layout = concat layouts
    haveCols = map fst (concat (take (length have) layouts))
    xCols = map fst (concat (drop (length have) layouts))
    -- \| 这一对列是不是两侧之间的等值键
    pair a b = case (resolveColumnIdentity layout a, resolveColumnIdentity layout b) of
        (Right (left, leftKey), Right (right, rightKey))
            | left `elem` haveCols, right `elem` xCols -> bigger (distinctOn db have leftKey) (distinctOf db x rightKey)
            | right `elem` haveCols, left `elem` xCols -> bigger (distinctOn db have rightKey) (distinctOf db x leftKey)
        _ -> Nothing
    -- \| 两个可选统计取大的那个
    bigger (Just a) (Just b) = Just (max a b)
    bigger (Just a) Nothing = Just a
    bigger Nothing (Just b) = Just b
    bigger Nothing Nothing = Nothing

-- | 一次连接之后的大致行数
stepRows :: Database -> [RelOp] -> Integer -> RelOp -> [Expr] -> Integer
stepRows db have acc x conds = case keyDistinct db have x conds of
    Just v | v > 1, acc * rows > 0 -> max 1 (acc * rows `div` toInteger v)
    _ -> acc * rows
  where
    rows = toInteger (fromMaybe 1 (leafRows db x))

-- | 一批叶子按给定顺序连接，累加每一步的中间结果
chainCost :: Database -> [RelOp] -> [Expr] -> Integer
chainCost db (l : ls) conds = go [l] (toInteger (fromMaybe 1 (leafRows db l))) ls
  where
    -- \| 逐步接上后面的叶子
    go _ _ [] = 0
    go have acc (x : xs) =
        let card = stepRows db have acc x conds
         in card + go (have ++ [x]) card xs
chainCost _ [] _ = 0

-- | 贪心扩展一个顺序：每次挑中间结果最小的下一张
growOrder :: Database -> [RelOp] -> [Expr] -> [Int] -> [Int] -> [Int]
growOrder db leaves conds have rest = case rest of
    [] -> have
    i : is ->
        let next = cheapestBy costOf i is
         in growOrder db leaves conds (have ++ [next]) (filter (/= next) rest)
  where
    -- \| 这个前缀的估算成本
    costOf i = chainCost db [leaves !! k | k <- have ++ [i]] conds

-- | 每个起点贪心一遍，取最便宜的顺序
bestOrder :: Database -> [RelOp] -> [Expr] -> [RelOp]
bestOrder db leaves conds = pick (map start [0 .. n - 1])
  where
    n = length leaves
    -- \| 从第 i 张表开始的贪心顺序
    start i = [leaves !! k | k <- growOrder db leaves conds [i] (filter (/= i) [0 .. n - 1])]
    -- \| 成本最低的那个
    pick (o : os) = cheapestBy cost o os
    pick [] = []
    -- \| 一个顺序的估算成本
    cost o = chainCost db o conds

-- | 缓存候选成本，成本相同时保留先出现者
cheapestBy :: (a -> Integer) -> a -> [a] -> a
cheapestBy cost first rest = fst (foldl' cheaper (first, cost first) rest)
  where
    -- \| 只计算新候选的成本并保留较小者
    cheaper best@(_, bestCost) candidate =
        let candidateCost = cost candidate
         in if candidateCost < bestCost then (candidate, candidateCost) else best

-- | 统计齐全、没有除法且确实更省时给出新顺序
cheaperOrder :: Database -> [RelOp] -> [Expr] -> Maybe [RelOp]
cheaperOrder db leaves conds
    | length leaves < 3 || any (\e -> hasDivision e || hasSubquery e) conds = Nothing
    | any unknown leaves = Nothing
    | bestCost < textCost = Just best
    | otherwise = Nothing
  where
    -- \| 这个叶子是不是拿不到统计
    unknown x = case leafRows db x of
        Just _ -> False
        Nothing -> True
    best = bestOrder db leaves conds
    bestCost = chainCost db best conds
    textCost = chainCost db leaves conds

-- | 为本次候选连接的各输入分配独立来源
joinLayouts :: Database -> [RelOp] -> [[(ColumnId, String)]]
joinLayouts db = zipWith (\index -> relOpLayout db [index]) [0 ..]

-- | 按新顺序重建左深链，条件挂到两侧都齐的那一步
rebuildChain :: Database -> [RelOp] -> [Expr] -> RelOp
rebuildChain db leaves@(l : ls) conds = go (map fst firstLayout) l (zip ls laterLayouts) conds
  where
    layouts = joinLayouts db leaves
    layout = concat layouts
    firstLayout = concat (take 1 layouts)
    laterLayouts = drop 1 layouts
    -- \| 逐个接上后面的叶子
    go _ acc [] rest = applyConds rest acc
    go have acc ((x, columns) : xs) rest =
        let have' = have ++ map fst columns
            (now, later) = partition (columnsWithin layout have' . colsInExpr) rest
         in go have' (Join InnerJoin acc x (conjOf now)) xs later
    -- \| 若干条件用 AND 串起来
    conjOf [] = LitBool True
    conjOf (c : cs) = foldl And c cs
rebuildChain _ [] _ = Unit

-- | 挂不上去的条件套成 Filter
applyConds :: [Expr] -> RelOp -> RelOp
applyConds cs op = foldr Filter op cs

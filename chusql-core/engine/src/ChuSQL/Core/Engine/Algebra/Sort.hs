module ChuSQL.Core.Engine.Algebra.Sort (sortRows, sortRowsTopK, sortBoundRows, sortWithin, compareValue) where

import ChuSQL.Core.Engine.Algebra.Budget (charge, chargeRows, defaultQueryMemoryBytes, valueBytes)
import ChuSQL.Core.Engine.Algebra.Expr (evalExpr)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Model
import Data.List (sortBy)

-- 排序：按多列规格排出结果行，每列可升可降。

-- | 反转比较结果
flipOrdering :: Ordering -> Ordering
flipOrdering LT = GT
flipOrdering GT = LT
flipOrdering EQ = EQ

-- | 取出排序键（按 spec 顺序，每行只查一次）
sortKey :: [(String, SortDir)] -> Row -> [Maybe Value]
sortKey spec row = [lookup col row | (col, _) <- spec]

-- | 比较两个排序键
compareKeys :: [SortDir] -> [Maybe Value] -> [Maybe Value] -> Ordering
compareKeys [] _ _ = EQ
compareKeys (dir : rest) (a : as) (b : bs) =
    case (a, b) of
        (Just v1, Just v2) ->
            case compareValue v1 v2 of
                EQ -> compareKeys rest as bs
                o -> if dir == Desc then flipOrdering o else o
        _ -> compareKeys rest as bs
compareKeys _ _ _ = EQ

-- | 按排序规格排序若干行
sortRows :: [(String, SortDir)] -> [Row] -> [Row]
sortRows [] rows = rows
sortRows spec rows = map snd (sortBy cmp (map decorate rows))
  where
    -- \| 取键并带上原行
    decorate row = (sortKey spec row, row)
    -- \| 比较两个带键的行
    cmp (k1, _) (k2, _) = compareKeys (map snd spec) k1 k2

-- | 只取前 k 行：分块排序后稳定归并，与全排序前缀一致
sortRowsTopK :: [(String, SortDir)] -> Int -> [Row] -> [Row]
sortRowsTopK _ k _ | k <= 0 = []
sortRowsTopK spec k rows
    | null spec = take k rows
    | otherwise = map snd (reduce (map sortChunk (chunksOf k rows)))
  where
    -- \| 一块内稳定排序并预存排序键
    sortChunk chunk = sortBy cmp (map decorate chunk)
    -- \| 行与它的排序键
    decorate row = (sortKey spec row, row)
    -- \| 按当前规格比较两行
    cmp (left, _) (right, _) = compareKeys directions left right
    directions = map snd spec
    -- \| 逐层两两归并直到只剩一块
    reduce [] = []
    reduce [only] = only
    reduce layer = reduce (pairwise layer)
    pairwise (a : b : rest) = mergeTwo a b : pairwise rest
    pairwise rest = rest
    -- \| 稳定归并两块，只保留前 k 行
    mergeTwo = go k
    go 0 _ _ = []
    go n [] ys = take n ys
    go n xs [] = take n xs
    go n (a : as) (b : bs)
        | cmp a b == GT = b : go (n - 1) (a : as) bs
        | otherwise = a : go (n - 1) as (b : bs)

-- | 按 k 切块
chunksOf :: Int -> [a] -> [[a]]
chunksOf n = go
  where
    go [] = []
    go ys = case splitAt n ys of
        (chunk, rest) -> chunk : go rest

-- | 用绑定槽位取键并稳定排序
sortBoundRows :: [(Expr, SortDir)] -> Row -> [Row] -> Either String [Row]
sortBoundRows spec outer = sortWithin defaultQueryMemoryBytes Nothing (Right (spec, outer))

-- | 分批稳定保留前 k 行，全排序逐行校验键空间
sortWithin :: Int -> Maybe Int -> Either [(String, SortDir)] ([(Expr, SortDir)], Row) -> [Row] -> Either String [Row]
sortWithin budget limit ordering rows
    | null directions = Right (take k rows)
    | otherwise = do
        free <- chargeRows "sort input" budget rows
        go free free [] [] 0 rows
  where
    k = maybe maxBound (max 0) limit
    directions = either (map snd) (map snd . fst) ordering
    -- | 保留缺列与绑定表达式各自的语义
    keys row = case ordering of
        Left spec -> Right (sortKey spec row)
        Right (spec, outer) -> mapM (\(expression, _) -> Just <$> evalExpr expression (row ++ outer)) spec
    -- | 同键优先保留较早输入的行
    compareRows (left, _, _) (right, _, _) = compareKeys directions left right
    -- | 归并时旧批次始终在新批次之前
    merge kept batch = take k (sortBy compareRows (kept ++ reverse batch))
    -- | 即使前缀已满也按输入顺序检查表达式错误
    go _ _ kept batch _ [] = Right [row | (_, row, _) <- merge kept batch]
    go capacity free kept batch count (row : rest) = do
        values <- keys row
        let bytes = foldl' (\n key -> n + 40 + maybe 0 valueBytes key) 80 values
        available <- charge "sort keys" free bytes
        let next = (values, row, bytes) : batch
        if count + 1 < k
            then go capacity available kept next (count + 1) rest
            else do
                let best = merge kept next
                    remaining = foldl' (\n (_, _, used) -> n - used) capacity best
                remaining `seq` go capacity remaining best [] 0 rest

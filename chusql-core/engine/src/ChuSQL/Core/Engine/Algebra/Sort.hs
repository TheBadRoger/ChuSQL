module ChuSQL.Core.Engine.Algebra.Sort (sortRows, sortRowsTopK, sortBoundRows, RowOrdering, sortWithin, sortWithinIO, compareValue) where

import ChuSQL.Core.Engine.Algebra.Budget (charge, chargeRows, defaultQueryMemoryBytes, valueBytes)
import ChuSQL.Core.Engine.Algebra.Expr (evalExpr)
import ChuSQL.Core.Engine.Algebra.ExternalSort (externalSort)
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
    cmp (left, _) (right, _) = compareKeys dirs left right
    dirs = map snd spec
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

type RowOrdering = Either [(String, SortDir)] ([(Expr, SortDir)], Row)

data SortResult = Sorted [Row] | NeedRuns Int

-- | 纯内存调用无法使用临时文件
sortWithin :: Int -> Maybe Int -> RowOrdering -> [Row] -> Either String [Row]
sortWithin budget limit ordering rows = do
    result <- trySort budget limit ordering rows
    case result of
        Sorted output -> Right output
        NeedRuns _ -> Left "query_memory_limit: sort keys"

-- | 输入可容纳而键超限时使用外部归并
sortWithinIO :: Int -> Maybe Int -> RowOrdering -> [Row] -> IO (Either String [Row])
sortWithinIO budget limit ordering rows = case trySort budget limit ordering rows of
    Left err -> pure (Left err)
    Right (Sorted output) -> pure (Right output)
    Right (NeedRuns free) -> externalSort budget free limit (rowKeys ordering) keyBytes (compareKeys (directions ordering)) rows

-- | 两条排序路径共用方向和取键规则
directions :: RowOrdering -> [SortDir]
directions = either (map snd) (map snd . fst)

-- | 保留缺列与绑定表达式各自的语义
rowKeys :: RowOrdering -> Row -> Either String [Maybe Value]
rowKeys (Left spec) row = Right (sortKey spec row)
rowKeys (Right (spec, outer)) row = mapM (\(expression, _) -> Just <$> evalExpr expression (row ++ outer)) spec

-- | 计入排序记录、键和变长载荷
keyBytes :: [Maybe Value] -> Int
keyBytes = foldl' (\n key -> n + 40 + maybe 0 valueBytes key) 80

-- | 分批稳定保留前 k 行，全排序逐行校验键空间
trySort :: Int -> Maybe Int -> RowOrdering -> [Row] -> Either String SortResult
trySort budget limit ordering rows
    | null dirs = Right (Sorted (take k rows))
    | otherwise = do
        free <- chargeRows "sort input" budget rows
        go free free [] [] 0 rows
  where
    k = maybe maxBound (max 0) limit
    dirs = directions ordering
    -- | 同键优先保留较早输入的行
    compareRows (left, _, _) (right, _, _) = compareKeys dirs left right
    -- | 归并时旧批次始终在新批次之前
    merge kept batch = take k (sortBy compareRows (kept ++ reverse batch))
    -- | 即使前缀已满也按输入顺序检查表达式错误
    go _ _ kept batch _ [] = Right (Sorted [row | (_, row, _) <- merge kept batch])
    go capacity free kept batch count (row : rest) = do
        values <- rowKeys ordering row
        let bytes = keyBytes values
            next = (values, row, bytes) : batch
        case charge "sort keys" free bytes of
            Left _ -> Right (NeedRuns capacity)
            Right available
                | count + 1 < k -> go capacity available kept next (count + 1) rest
                | otherwise -> do
                    let best = merge kept next
                        remaining = foldl' (\n (_, _, used) -> n - used) capacity best
                    remaining `seq` go capacity remaining best [] 0 rest

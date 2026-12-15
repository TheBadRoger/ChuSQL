module ChuSQL.Core.Engine.Algebra.Cost (tableMetaOf, probeCost, pointRows, rangeRows, selectivityOf, indexCheaper) where

import ChuSQL.Core.Model
import Data.Maybe (fromMaybe)

-- 统计与成本估算：行数、不同值数、列直方图与索引探路页数。

-- | 表统计，拿不到就是 Nothing
tableMetaOf :: Database -> String -> Maybe TableMeta
tableMetaOf db t = lookup t db >>= tableMeta

-- | 索引探路的页数：B+Tree 高度
probeCost :: Int -> Int
probeCost rows = max 1 (ceiling (logBase 2 (fromIntegral (max 2 rows) :: Double)))

-- | 小整数域按桶估算，其余按非空行均摊
pointRows :: TableMeta -> String -> Value -> Int
pointRows m col value = case (value, histogramFor m col) of
    (VInt n, Just (Histogram lo hi buckets))
        | not (null buckets), lo <= hi, abs lo < 2 ** 53, abs hi < 2 ** 53 ->
            let x = fromIntegral n
                count = length buckets
                total = min rows (sum buckets)
                bucket = min (count - 1) (floor ((x - lo) / (hi - lo) * fromIntegral count))
             in if x < lo || x > hi then 0
                else if hi == lo then total
                else if hi - lo < fromIntegral count then min total (buckets !! bucket)
                else average total
    _ -> average rows
  where
    rows = max 0 (metaRowCount m)
    -- | 直方图不包含空值，估计不能超过总量
    average total = case [d | (c, d, _) <- metaDistinct m, c == col, d > 1] of
        d : _ | total > 0 -> max 1 (total `div` d)
        _ -> total

-- | 范围扫描的估算命中行数：有直方图按桶算，没有按四分之一
rangeRows :: TableMeta -> String -> Maybe (Value, Bool) -> Maybe (Value, Bool) -> Int
rangeRows m col lo hi = case histogramFor m col of
    Just h -> estimateRows h lo hi
    Nothing -> max 0 (metaRowCount m) `div` 4

-- | 直方图估算区间命中行数：按桶算交集占比
estimateRows :: Histogram -> Maybe (Value, Bool) -> Maybe (Value, Bool) -> Int
estimateRows h lo hi = max 0 (min total (round (sum (zipWith overlap [0 ..] (histBuckets h)))))
  where
    total = sum (histBuckets h)
    width = if histHigh h > histLow h then (histHigh h - histLow h) / fromIntegral (length (histBuckets h)) else 0
    lower = fromMaybe (-(1 / 0)) (boundOf lo)
    upper = fromMaybe (1 / 0) (boundOf hi)
    -- \| 第 i 个桶与区间重叠的行数
    overlap :: Int -> Int -> Double
    overlap i count
        | width <= 0 = if lower <= histLow h && histLow h <= upper then fromIntegral count else 0
        | otherwise = fromIntegral count * hit / width
      where
        start = histLow h + width * fromIntegral i
        hit = max 0 (min (start + width) upper - max start lower)

-- | 区间选择率：直方图命中的比例；没有直方图给 Nothing
selectivityOf :: TableMeta -> String -> Maybe (Value, Bool) -> Maybe (Value, Bool) -> Maybe Double
selectivityOf m col lo hi = case histogramFor m col of
    Nothing -> Nothing
    Just h
        | total <= 0 -> Nothing
        | otherwise -> Just (fromIntegral (estimateRows h lo hi) / fromIntegral total)
      where
        total = sum (histBuckets h)

-- | 边界值转成参与估值的小数；非数值给 Nothing
boundOf :: Maybe (Value, Bool) -> Maybe Double
boundOf (Just (VInt n, _)) = Just (fromIntegral n)
boundOf (Just (VFloat d, _)) = Just d
boundOf _ = Nothing

-- | 有索引且探路加命中比全表扫便宜
indexCheaper :: TableMeta -> String -> Int -> Bool
indexCheaper m col est = col `elem` metaIndexes m && probeCost rows + est < rows
  where
    rows = max 0 (metaRowCount m)

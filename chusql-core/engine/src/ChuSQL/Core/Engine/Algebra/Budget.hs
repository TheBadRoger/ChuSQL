module ChuSQL.Core.Engine.Algebra.Budget (
    defaultQueryMemoryBytes,
    charge,
    chargeRows,
    rowBytes,
    valueBytes,
    textBytes,
) where

import ChuSQL.Core.Model (Row, Value (..))
import ChuSQL.Core.Runtime (RuntimeValue (..))
import Control.Monad (foldM)

-- 每条查询独立估算常驻行、键和工作区的字节数。
-- 列名与类型描述按共享引用计，文本按字符链表计。

-- | 默认每条查询可用 64 MiB
defaultQueryMemoryBytes :: Int
defaultQueryMemoryBytes = 64 * 1024 * 1024

-- | 扣减前检查余量，超限不返回部分结果
charge :: String -> Int -> Int -> Either String Int
charge stage remaining bytes
    | bytes < 0 || bytes > remaining = Left ("query_memory_limit: " ++ stage)
    | otherwise = Right (remaining - bytes)

-- | 逐行计量，超限时停止读取后续行
chargeRows :: String -> Int -> [Row] -> Either String Int
chargeRows stage = foldM (\remaining row -> charge stage remaining (rowBytes row))

-- | 估算行、列单元和变长载荷
rowBytes :: Row -> Int
rowBytes = foldl' (\n (_, value) -> n + 64 + valueBytes value) 32

-- | 估算字符链表占用
textBytes :: String -> Int
textBytes text = 32 * length text

-- | 计入枚举与嵌套值的动态载荷
valueBytes :: Value -> Int
valueBytes VDecimal{} = 176
valueBytes (VStr s) = 16 + textBytes s
valueBytes (VEnum _ _ s) = 32 + textBytes s
valueBytes (VRuntime _ value) = 24 + runtimeBytes value
valueBytes _ = 16

-- | 递归计入容器和元素
runtimeBytes :: RuntimeValue -> Int
runtimeBytes (RString s) = 16 + textBytes s
runtimeBytes (RMaybe child) = 16 + maybe 0 runtimeBytes child
runtimeBytes (RList values) = foldl' (\n v -> n + 24 + runtimeBytes v) 16 values
runtimeBytes (RTuple values) = runtimeBytes (RList values)
runtimeBytes _ = 16

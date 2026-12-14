{-# LANGUAGE OverloadedStrings #-}

module ChuSQL.CLI.Format (
    OutputFormat (..),
    parseFormat,
    formatName,
    renderResult,
    renderTable,
    renderRows,
    renderCsv,
    renderJson,
    displayValue,
) where

import ChuSQL.Core.Model (Value (..), decimalText)
import ChuSQL.Core.Protocol (valueFromJSON)
import ChuSQL.Driver.Result (QueryResult (..))
import Data.Aeson.Types (parseEither)
import ChuSQL.Core.Runtime (renderRuntimeValue)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)

-- 结果输出：表格、JSON、CSV 三种格式。

data OutputFormat = FormatTable | FormatJson | FormatCsv
    deriving (Eq, Show)

-- | 格式的对外名字
formatName :: OutputFormat -> Text
formatName FormatTable = "table"
formatName FormatJson = "json"
formatName FormatCsv = "csv"

-- | 认一个格式名
parseFormat :: Text -> Maybe OutputFormat
parseFormat raw = case T.toLower (T.strip raw) of
    "table" -> Just FormatTable
    "json" -> Just FormatJson
    "csv" -> Just FormatCsv
    _ -> Nothing

-- | 按格式渲染查询结果
renderResult :: OutputFormat -> QueryResult -> Text
renderResult FormatTable = renderTable
renderResult FormatJson = renderJson
renderResult FormatCsv = renderCsv

-- | 紧凑 JSON，方便管道里再用
renderJson :: QueryResult -> Text
renderJson = decodeUtf8 . BL.toStrict . A.encode

-- | 渲染成 CSV
renderCsv :: QueryResult -> Text
renderCsv result = T.unlines (header : map rowLine (qrRows result))
  where
    header = T.intercalate "," (map csvField (qrColumns result))
    -- \| 拼一行 CSV
    rowLine row = T.intercalate "," (map (csvField . csvCell) row)

-- | CSV 里的空值就是空字段
csvCell :: A.Value -> Text
csvCell A.Null = ""
csvCell value = displayValue value

-- | 按 RFC 4180 给需要的字段加引号
csvField :: Text -> Text
csvField field
    | T.any (`elem` (",\"\n\r" :: String)) field = "\"" <> T.replace "\"" "\"\"" field <> "\""
    | otherwise = field

-- | 渲染成等宽表格
renderTable :: QueryResult -> Text
renderTable result
    | null (qrColumns result) = "OK"
    | otherwise = renderRows (qrColumns result) (map (map displayValue) (qrRows result))

-- | 画一张等宽表，列太宽就截断
renderRows :: [Text] -> [[Text]] -> Text
renderRows columns rawRows = T.unlines (border : headerLine : border : body ++ [border, summary])
  where
    widths = [columnWidth index | index <- [0 .. length columns - 1]]
    -- \| 一列的显示宽度，有上限
    columnWidth index =
        min maxColumnWidth (maximum (T.length (columns !! index) : [T.length (cellAt row index) | row <- rawRows]))
    maxColumnWidth = 64
    -- \| 取某行某列，缺的当空
    cellAt row index = if index < length row then row !! index else ""
    -- \| 拼一行带竖线的表行
    cellLine cells = "| " <> T.intercalate " | " (zipWith pad widths (cells ++ repeat "")) <> " |"
    headerLine = cellLine columns
    body = map cellLine rawRows
    border = "+" <> T.intercalate "+" ["-" <> T.replicate (width + 2) "-" | width <- widths] <> "+"
    summary = "(" <> T.pack (show (length rawRows)) <> " row" <> (if length rawRows == 1 then "" else "s") <> ")"

-- | 补到指定宽度，超出的按 ... 截断
pad :: Int -> Text -> Text
pad width text = clipped <> T.replicate (width - T.length clipped) " "
  where
    clipped
        | T.length text <= width = text
        | width <= 3 = T.take width text
        | otherwise = T.take (width - 3) text <> "..."

-- | 把值转成可显示的文本
displayValue :: A.Value -> Text
displayValue A.Null = "NULL"
displayValue (A.String value) = value
displayValue (A.Bool True) = "true"
displayValue (A.Bool False) = "false"
displayValue value@(A.Number _) = decodeUtf8 (BL.toStrict (A.encode value))
displayValue value = case parseEither valueFromJSON value of
    Right decoded -> displayCoreValue decoded
    Left _ -> decodeUtf8 (BL.toStrict (A.encode value))

-- 使用已有格式展示可识别的内核值。
displayCoreValue :: Value -> Text
displayCoreValue VNull = "NULL"
displayCoreValue (VInt n) = T.pack (show n)
displayCoreValue (VDecimal n) = T.pack (decimalText n)
displayCoreValue (VFloat d) = T.pack (show d)
displayCoreValue (VStr s) = T.pack s
displayCoreValue (VEnum _ _ label) = T.pack label
displayCoreValue (VBool True) = "true"
displayCoreValue (VBool False) = "false"
displayCoreValue (VRuntime _ value) = T.pack (renderRuntimeValue value)

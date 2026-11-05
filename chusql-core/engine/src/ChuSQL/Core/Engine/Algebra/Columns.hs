module ChuSQL.Core.Engine.Algebra.Columns (columnLayout, resolveColumnIdentity, resolveColumnSlot, columnsWithin, requiredColumns) where

import ChuSQL.Core.Engine.Syntax.AST (ColumnId (..), SourceId (..))
import ChuSQL.Core.Model (resolveColumn)

-- 统一 schema 名称解析、列身份定位及优化时的输入归属判断。

-- | 按单行原始列序号分配身份
columnLayout :: [String] -> [(ColumnId, String)]
columnLayout columns = [(ColumnId (SourceId []) slot, name) | (slot, name) <- zip [0 ..] columns]

-- | 名称必须在当前布局中唯一解析
resolveColumnIdentity :: [(ColumnId, String)] -> String -> Either String (ColumnId, String)
resolveColumnIdentity layout name = do
    (key, identity) <- resolveColumn name [(key, identity) | (identity, key) <- layout]
    Right (identity, key)

-- | 只按指定布局的身份解析位置和显示名
resolveColumnSlot :: [(ColumnId, String)] -> ColumnId -> String -> Either String (Int, String)
resolveColumnSlot layout cid name =
    let matches = [(slot, key) | (slot, (identity, key)) <- zip [0 ..] layout, identity == cid]
     in case filter ((== name) . snd) matches ++ matches of
            match : _ -> Right match
            [] -> Left ("unknown column identity: " ++ name)

-- | 仅在全部引用唯一且属于输入时允许下推
columnsWithin :: [(ColumnId, String)] -> [ColumnId] -> [String] -> Bool
columnsWithin layout available names = case mapM (resolveColumnIdentity layout) names of
    Right references -> all ((`elem` available) . fst) references
    Left _ -> False

-- | 按身份把所需列映射到某个输入的显示名
requiredColumns :: [(ColumnId, String)] -> [(ColumnId, String)] -> [String] -> Maybe [String]
requiredColumns layout available names = case mapM (resolveColumnIdentity layout) names of
    Left _ -> Nothing
    Right references -> Just [key | (cid, name) <- references, Right (_, key) <- [resolveColumnSlot available cid name]]

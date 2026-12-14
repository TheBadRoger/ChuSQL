module ChuSQL.Core.Engine.ForeignKey (relatedTables, checkReferences, checkReferenceTypes, protectReference, cascadeDelete) where

import ChuSQL.Core.Model
import Control.Monad (unless, when)
import Data.HashSet qualified as HS
import Data.Char (toLower)
import Data.List (isPrefixOf, nub, partition)

-- 单列外键的结构依赖、最终行集校验与内存事务的级联删除。

-- | 枚举子列、父键和删除策略
edges :: Database -> [(String, String, String, String, Bool)]
edges db =
    [ (child, field, parent, key, cascade)
    | (child, table) <- db, (field, column) <- tableCols table
    , Just (parent, key, cascade) <- [columnReference column]
    ]

-- | 收集受同一组外键约束的表
relatedTables :: Database -> [String] -> [String]
relatedTables db = expand
  where
    links = edges db
    -- | 保留已发现的表并逐层扩展
    expand names =
        let more = [name | (child, _, parent, _, _) <- links, child `elem` names || parent `elem` names, name <- [child,parent], name `notElem` names]
         in if null more then names else expand (names ++ nub more)

-- | 仅允许引用已存在的同类型唯一列
checkReferenceTypes :: Database -> String -> [(String, Column)] -> Either String ()
checkReferenceTypes db child = mapM_ check
  where
    -- | 级联沿整数身份键删除，禁止自引用
    check (_, column) = case columnReference column of
        Nothing -> Right ()
        Just (parent, key, cascade) -> do
            when (parent == child || any (isPrefixOf "__system_" . map toLower) [parent, child]) (Left "foreign key: invalid parent table")
            table <- lookupTable db parent
            target <- maybe (Left "foreign key: unknown parent column") Right (lookup key (tableCols table))
            let ty = columnType target
            unless (columnUnique target || columnPrimaryKey target) (Left "foreign key: parent key must be unique")
            unless (ty == columnType column && supported ty)
                (Left "foreign key: expected matching integer or text columns")
            when (cascade && (key /= "id" || not (integerType ty))) (Left "foreign key: cascade requires an integer parent id")
    -- | 仅允许有一致存储判等规则的基础类型
    supported CChar{} = True
    supported CVarchar{} = True
    supported ty = ty `elem` [CInt, CSmallInt, CBigInt, CStr]

-- | 父表或父键存在入边时禁止破坏依赖
protectReference :: Database -> String -> Maybe String -> Either String ()
protectReference db name field =
    when (any referenced (edges db)) (Left "foreign key: parent is still referenced")
  where
    -- | 删除整张表时命中所有入边
    referenced (_, _, parent, key, _) = name == parent && maybe True (== key) field

-- | 在同一候选视图检查子行，允许空引用
checkReferences :: Database -> [String] -> Either String ()
checkReferences db names = mapM_ check (edges db)
  where
    -- | 每条外键仅构造一次父键集合
    check (child, field, parent, key, _)
        | child `notElem` names && parent `notElem` names = Right ()
        | otherwise = do
            parents <- tableRows <$> lookupTable db parent
            children <- tableRows <$> lookupTable db child
            let keys = HS.fromList [v | row <- parents, Just v <- [lookup key row], v /= VNull]
            unless (all (maybe True (\v -> v == VNull || HS.member v keys) . lookup field) children)
                (Left ("foreign key violation: " ++ child ++ "." ++ field ++ " references " ++ parent ++ "." ++ key))

-- | 从被删除的父行逐层传播到子表
cascadeDelete :: String -> [Int] -> Database -> Database
cascadeDelete target ids db = remove db target "id" (HS.fromList (map VInt ids))
  where
    links = edges db
    -- | 只传播实际删除的非空身份键
    remove current name field keys = case lookup name current of
        Just table | not (HS.null keys) ->
            let (deleted, kept) = partition (maybe False (`HS.member` keys) . lookup field) (tableRows table)
                removed = HS.fromList [v | row <- deleted, Just v <- [lookup "id" row], v /= VNull]
                next = [(n, if n == name then t{tableRows = kept} else t) | (n,t) <- current]
             in foldl (\tables (child, col) -> remove tables child col removed) next
                    [(child, col) | (child, col, parent, _, True) <- links, parent == name]
        _ -> current

module ChuSQL.Core.Engine.ForeignKey (relatedTables, checkReferences, checkReferenceTypes, protectReference, cascadeDelete, readReferenceSlice) where

import ChuSQL.Core.Model
import ChuSQL.Core.Protocol (SnapshotRange (..), SnapshotSlice (..))
import Control.Monad (unless, when)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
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

-- | 首次写入外键树时只读取受影响的快照行
readReferenceSlice :: Monad m => (String -> Maybe [String] -> SnapshotSlice -> m (Either String Database)) -> Database -> Bool -> (String, SnapshotSlice, [Int]) -> m (Either String [(String, (SnapshotSlice, Table))])
readReferenceSlice fetch db deleting (target, spec, newKeys) = runExceptT $ do
    table <- readTable target Nothing spec
    related <- if deleting
        then children [target] target (ids table)
        else concat <$> mapM (parents table) [(field, parent) | (child, field, parent, _, _) <- links, child == target]
    pure ((target, (spec, table)) : related)
  where
    links = edges db
    -- | 快照请求只应返回指定的一张表
    readTable name columns slice = do
        tables <- ExceptT (fetch name columns slice)
        maybe (throwE "missing foreign key snapshot") pure (lookup name tables)
    -- | 唯一主键投影足以验证更新后的引用
    parents table (field, parent) = do
        let keys = newKeys ++ [key | row <- tableRows table, Just (VInt key) <- [lookup field row]]
            slice = SnapshotKeys keys
        found <- readTable parent (Just ["id"]) slice
        pure [(parent, (slice, found))]
    -- | 只沿实际命中的级联边继续查找
    children _ _ [] = pure []
    children seen name keys = concat <$> mapM (branch seen keys)
        [(child, field, cascade) | (child, field, parent, _, cascade) <- links, parent == name]
    -- | 限制删除的子行也需交给引擎检查
    branch seen keys (child, field, cascade) = do
        when (child `elem` seen) (throwE "foreign key: circular cascade")
        let columns = Just ["id", field]
            -- | 索引和无索引快照共用等值区间
            matching key = let edge = Just (VInt key, True)
                            in readTable child columns (SnapshotSlice (Just (SnapshotRange field edge edge)) Nothing)
        batches <- mapM matching keys
        let found = concatMap ids batches
            slice = SnapshotKeys found
        if null found
            then pure []
            else do
                -- 多个父键的命中行需要恢复原始快照顺序。
                table <- case batches of
                    [one] -> pure one
                    _ -> readTable child columns slice
                rest <- if cascade then children (child : seen) child found else pure []
                pure ((child, (slice, table)) : rest)
    -- | 目标和级联子表均已验证为整数主键
    ids table = [key | row <- tableRows table, Just (VInt key) <- [lookup "id" row]]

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

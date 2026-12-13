module ChuSQL.Core.Engine.Runtime.Query (
    BoundQuery,
    queryTypes,
    queryReads,
    bindQuery,
    bindSnapshotQuery,
    queryPoint,
    executeQueryM,
) where

import ChuSQL.Core.Engine.Algebra.Eval (evalRelOpM)
import ChuSQL.Core.Engine.Algebra.Expr (evalExpr, hasSubquery)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..))
import ChuSQL.Core.Engine.Algebra.Optimize (pushProject)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Runtime.Dependencies (domainDependencies, queryTables, validateDependencies)
import ChuSQL.Core.Engine.Runtime.Relation (bindOptimizedRelOp, bindRelOpColumns, bindRelOpIdentities)
import ChuSQL.Core.Engine.Semantic (prepare, querySchema)
import ChuSQL.Core.Engine.Storage (MonadStorage (schema, withSchemaGuard))
import ChuSQL.Core.Engine.Syntax.AST (Expr (..), Statement)
import ChuSQL.Core.Model
import Data.Bifunctor (second)
import Data.List (nub)

-- SQL 查询绑定边界：保存解析后的类型、函数身份及输出 schema。

-- | 保存仅由 schema 绑定的执行计划
data BoundQuery = BoundQuery Database Database [(String, ColumnType)] RelOp [(String, Maybe [String])]

-- | 保留查询输出的完整 SQL 类型及参数
queryTypes :: BoundQuery -> [(String, ColumnType)]
queryTypes (BoundQuery _ _ types _ _) = types

-- | 从扫描布局提取读取列，复杂子查询保守读取完整行
queryReads :: BoundQuery -> [(String, Maybe [String])]
queryReads (BoundQuery _ _ _ _ readsNeeded) = readsNeeded

-- | 汇总计划的读取需求，供缓存计划复用
planReads :: [String] -> RelOp -> [(String, Maybe [String])]
planReads dependencies plan =
    [(name, columns name) | name <- dependencies]
  where
    -- \| 合并同表的全部扫描需求
    columns name = case requirements of
        Nothing -> Nothing
        Just scans -> case [cols | (table, cols) <- scans, table == name] of
            [] -> Nothing
            values -> nub . concat <$> sequence values
    requirements = scanReads plan
    -- \| 子查询表达式保持完整布局，其余沿算子树收集
    scanReads op = case op of
        Scan _ table cols -> Just [(table, cols)]
        Lookup _ table _ _ -> Just [(table, Nothing)]
        Range _ table _ _ _ -> Just [(table, Nothing)]
        Compute items child | not (any (hasSubquery . snd) items) -> scanReads child
        Filter expression child | not (hasSubquery expression) -> scanReads child
        Project _ child -> scanReads child
        Distinct child -> scanReads child
        Limit _ child -> scanReads child
        Derived _ child -> scanReads child
        Sort _ child -> scanReads child
        BoundSort items child | not (any (hasSubquery . fst) items) -> scanReads child
        Aggregate _ items child | not (any (hasSubquery . snd) items) -> scanReads child
        BoundAggregate keys items child | not (any (hasSubquery . snd) (keys ++ items)) -> scanReads child
        Join _ left right condition | not (hasSubquery condition) -> (++) <$> scanReads left <*> scanReads right
        Unit -> Just []
        _ -> Nothing

-- | 绑定 SQL 查询并优化确定的计划
bindQuery :: Database -> Statement -> Either String BoundQuery
bindQuery = bindQueryWith bindOptimizedRelOp

-- | 快照由会话加载，保留等值过滤以便投影和复核
bindSnapshotQuery :: Database -> Statement -> Either String BoundQuery
bindSnapshotQuery = bindQueryWith bindSnapshot
  where
    -- | 只对候选点查保留投影和原始谓词
    bindSnapshot db outer plan
        | Just _ <- pointKey db plan =
            bindRelOpIdentities db outer (pushProject db ["*"] plan) >>= bindRelOpColumns db outer
        | otherwise = bindOptimizedRelOp db outer plan

-- | 以最终绑定的列槽位和表结构复核点查键
queryPoint :: BoundQuery -> Maybe (String, Int)
queryPoint (BoundQuery db _ _ plan _) = pointKey db plan

-- | 只接受单表整数 id 等值，排除可能再次读表的子查询
pointKey :: Database -> RelOp -> Maybe (String, Int)
pointKey db plan = case plan of
    Project _ child -> pointKey db child
    Compute items child | not (any (hasSubquery . snd) items) -> pointKey db child
    Limit _ child -> pointKey db child
    Filter (Eq ref literal) (Scan alias table _)
        | Just name <- reference ref
        , unqualify alias name == "id"
        , Just source <- lookup table db
        , Just column <- lookup "id" (tableCols source)
        , columnType column `elem` [CInt, CBigInt, CSmallInt]
        , Just key <- integerLiteral literal -> Just (table, key)
    _ -> Nothing
  where
    -- | 分别识别投影前的列名和绑定后的槽位
    reference (Col name) = Just name
    reference (ColumnSlot _ name) = Just name
    reference _ = Nothing
    -- | 负号由解析器单独表示，复用原有求值规则
    integerLiteral (LitInt key) = Just key
    integerLiteral negative@(Neg LitInt{}) | Right (VInt key) <- evalExpr negative [] = Just key
    integerLiteral _ = Nothing

-- | 共用语义检查、依赖收集和输出布局
bindQueryWith :: (Database -> [String] -> RelOp -> Either String RelOp) -> Database -> Statement -> Either String BoundQuery
bindQueryWith bindPlan catalog statement = do
    let schemaOnly = [(name, table{tableRows = []}) | (name, table) <- catalog]
    resolved <- prepare schemaOnly statement
    columns <- querySchema schemaOnly resolved
    plan <- translate resolved
    bound <- bindPlan schemaOnly [] plan
    let sources = queryTables resolved
        dependencies = sources ++ domainDependencies schemaOnly sources
        guardedTables = [(name, table) | (name, table) <- schemaOnly, name `elem` dependencies]
    Right (BoundQuery schemaOnly guardedTables (map (second columnType) columns) bound (planReads dependencies bound))

-- | 执行绑定查询并校验输出类型
executeQueryM :: (MonadStorage m) => BoundQuery -> m (Either String [Row])
executeQueryM (BoundQuery catalog guardedTables columns plan _) = do
    current <- schema
    case current >>= validateDependencies guardedTables of
        Left err -> pure (Left err)
        Right () -> do
            result <-
                withSchemaGuard
                    guardedTables
                    (evalRelOpM catalog plan)
            pure (result >>= mapM validateRow)
  where
    -- \| 校验完整输出行而不重新解析函数
    validateRow row
        | map fst row /= map fst columns = Left "bound query output schema mismatch"
        | otherwise = mapM validateColumn (zip columns row)
    -- \| 校验输出列的物理值
    validateColumn ((name, ty), (_, value))
        | valueFits ty value = Right (name, value)
        | otherwise = Left ("bound query output type mismatch: " ++ name)

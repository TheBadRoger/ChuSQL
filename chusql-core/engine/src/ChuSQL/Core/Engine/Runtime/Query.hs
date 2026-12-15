module ChuSQL.Core.Engine.Runtime.Query (
    BoundQuery,
    queryTypes,
    queryReads,
    bindQuery,
    bindSnapshotQuery,
    querySlice,
    snapshotRange,
    executeQueryM,
    executeQueryWithBudgetM,
    defaultQueryMemoryBytes,
) where

import ChuSQL.Core.Engine.Algebra.Budget (defaultQueryMemoryBytes)
import ChuSQL.Core.Engine.Algebra.Eval (evalRelOpWithBudgetM)
import ChuSQL.Core.Engine.Algebra.Expr (hasSubquery)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..))
import ChuSQL.Core.Engine.Algebra.Optimize (pushProject, scanBounds)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Runtime.Dependencies (domainDependencies, queryTables, validateDependencies)
import ChuSQL.Core.Engine.Runtime.Relation (bindOptimizedRelOp, bindRelOpColumns, bindRelOpIdentities)
import ChuSQL.Core.Engine.Semantic (prepare, querySchema)
import ChuSQL.Core.Engine.Storage (MonadStorage (schema, withSchemaGuard))
import ChuSQL.Core.Engine.Syntax.AST (Expr (And), Statement)
import ChuSQL.Core.Model
import ChuSQL.Core.Protocol (SnapshotRange (..), SnapshotSlice (..))
import Control.Applicative ((<|>))
import Control.Monad (guard)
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
        Derived _ _ child -> scanReads child
        Sort _ child -> scanReads child
        BoundSort items child | not (any (hasSubquery . fst) items) -> scanReads child
        Aggregate _ items child | not (any (hasSubquery . snd) items) -> scanReads child
        BoundAggregate keys items child | not (any (hasSubquery . snd) (keys ++ items)) -> scanReads child
        Join _ left right condition | not (hasSubquery condition) -> (++) <$> scanReads left <*> scanReads right
        SemiJoin _ _ _ left right _ -> (++) <$> scanReads left <*> scanReads right
        Unit -> Just []
        _ -> Nothing

-- | 绑定 SQL 查询并优化确定的计划
bindQuery :: Database -> Statement -> Either String BoundQuery
bindQuery = bindQueryWith bindOptimizedRelOp

-- | 快照由会话加载，保留原始过滤以便投影和复核
bindSnapshotQuery :: Database -> Statement -> Either String BoundQuery
bindSnapshotQuery = bindQueryWith bindSnapshot
  where
    -- | 只对可下推的扫描保留投影和原始谓词
    bindSnapshot db outer plan
        | Just _ <- snapshotSlice db plan =
            bindRelOpIdentities db outer (pushProject db ["*"] plan) >>= bindRelOpColumns db outer
        | otherwise = bindOptimizedRelOp db outer plan

-- | 以最终槽位和表结构复核快照范围
querySlice :: BoundQuery -> Maybe (String, SnapshotSlice)
querySlice (BoundQuery db _ _ plan _) = snapshotSlice db plan

-- | 仅跨过无子查询的输出投影，排序前不能截断
snapshotSlice :: Database -> RelOp -> Maybe (String, SnapshotSlice)
snapshotSlice db plan = case plan of
    Project _ child -> snapshotSlice db child
    Compute items child | not (any (hasSubquery . snd) items) -> snapshotSlice db child
    Limit n child -> source (Just n) child
    _ -> source Nothing plan
  where
    -- | 截断只允许直接扫描或无错误的类型匹配比较
    source _ (Sort _ child) = source Nothing child
    source _ (BoundSort items child) | not (any (hasSubquery . fst) items) = source Nothing child
    source limit@(Just _) (Scan _ table _) = Just (table, SnapshotSlice Nothing limit)
    source limit (Filter predicate (Scan alias table _)) = do
        range <- snapshotRange db alias table predicate
        Just (table, SnapshotSlice (Just range) limit)
    source _ _ = Nothing

-- | 读写共用单列区间及边界类型检查
snapshotRange :: Database -> Maybe String -> String -> Expr -> Maybe SnapshotRange
snapshotRange db alias table predicate = do
    let bounds = scanBounds db alias table
    (name, lo, hi) <- case predicate of
        And a b -> bounds predicate <|> bounds (And b a)
        _ -> bounds predicate
    column <- lookup table db >>= lookup name . tableCols
    guard (all (matches (columnType column) . fst) lo && all (matches (columnType column) . fst) hi)
    Just (SnapshotRange name lo hi)
  where
    -- | 只接受存储键顺序与 SQL 比较一致的类型
    matches ty VInt{} = ty `elem` [CInt, CBigInt, CSmallInt]
    matches CStr VStr{} = True
    matches CVarchar{} VStr{} = True
    matches _ _ = False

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
executeQueryM = executeQueryWithBudgetM defaultQueryMemoryBytes

-- | 每次执行绑定计划时使用新的查询预算
executeQueryWithBudgetM :: (MonadStorage m) => Int -> BoundQuery -> m (Either String [Row])
executeQueryWithBudgetM budget (BoundQuery catalog guardedTables columns plan _) = do
    current <- schema
    case current >>= validateDependencies guardedTables of
        Left err -> pure (Left err)
        Right () -> do
            result <-
                withSchemaGuard
                    guardedTables
                    (evalRelOpWithBudgetM budget catalog plan)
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

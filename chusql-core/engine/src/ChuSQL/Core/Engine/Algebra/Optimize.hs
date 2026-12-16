module ChuSQL.Core.Engine.Algebra.Optimize (optimize, pushProject, scanBounds) where

import ChuSQL.Core.Engine.Algebra.Columns (columnLayout, columnsWithin, requiredColumns, resolveColumnIdentity)
import ChuSQL.Core.Engine.Algebra.Cost (indexCheaper, pointRows, rangeRows, tableMetaOf)
import ChuSQL.Core.Engine.Algebra.Expr (colsInExpr, evalExpr, hasDivision, hasSubquery)
import ChuSQL.Core.Engine.Algebra.JoinOrder (reorderJoins)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..), SemiKind (..), hasBoundPlanColumns, relOpCols, relOpLayout)
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Syntax.AST (ColumnId, Expr (..), FromClause (..), JoinKind (..), Materialization (..), Statement (..), Subquery (..))
import ChuSQL.Core.Model
import Control.Monad (guard)
import Data.List (nub, partition)
import Data.Maybe (fromMaybe, isNothing)

-- 查询优化：谓词下推、投影下推、常量折叠、扫描方式与连接顺序选择。

-- | 把 AND 链拆成清单
splitConj :: Expr -> [Expr]
splitConj (And a b) = splitConj a ++ splitConj b
splitConj e = [e]

-- | 把条件清单用 AND 串起来
combineConj :: [Expr] -> Maybe Expr
combineConj [] = Nothing
combineConj (e : es) = Just (foldl And e es)

-- | 条件按列归属分两边
partitionPred :: [(ColumnId, String)] -> [ColumnId] -> [Expr] -> ([Expr], [Expr])
partitionPred layout have = foldr pick ([], [])
  where
    -- \| 按列归属收到左边或右边
    pick e (yes, no)
        | columnsWithin layout have (colsInExpr e) = (e : yes, no)
        | otherwise = (yes, e : no)

-- | 依次套上若干 Filter
applyFilters :: [Expr] -> RelOp -> RelOp
applyFilters es op = foldl (flip Filter) op es

-- | Filter 压在内连接上时下推
pushJoin :: Database -> Expr -> RelOp -> RelOp -> Expr -> RelOp
pushJoin db p l r c =
    let preds = splitConj p
        lCols = relOpLayout db [0] l
        rCols = relOpLayout db [1] r
        layout = lCols ++ rCols
        (lPs, rest1) = partitionPred layout (map fst lCols) preds
        (rPs, bothPs) = partitionPred layout (map fst rCols) rest1
        l' = applyFilters lPs l
        r' = applyFilters rPs r
        joined = Join InnerJoin l' r' c
     in case combineConj bothPs of
            Nothing -> joined
            Just p' -> Filter p' joined

-- | Filter 压在左连接上时只下推纯左表的谓词
pushLeftJoin :: Database -> Expr -> RelOp -> RelOp -> Expr -> RelOp
pushLeftJoin db p l r c =
    let left = relOpLayout db [0] l
        layout = left ++ relOpLayout db [1] r
        (lPs, rest) = partitionPred layout (map fst left) (splitConj p)
        joined = Join LeftJoin (applyFilters lPs l) r c
     in case combineConj rest of
            Nothing -> joined
            Just p' -> Filter p' joined

-- | 合并两层 Filter 或挪到 Sort 下
pushOne :: Database -> RelOp -> RelOp
pushOne _ (Filter p (Filter q x))
    | not (hasDivision p || hasDivision q) = Filter (And p q) x
pushOne _ (Filter p (Sort spec x))
    | not (hasDivision p) = Sort spec (Filter p x)
pushOne _ op = op

-- | 检查子计划中可能报错的除法
planHasDivision :: RelOp -> Bool
planHasDivision (Filter p x) = hasDivision p || planHasDivision x
planHasDivision (Join _ l r c) = hasDivision c || planHasDivision l || planHasDivision r
planHasDivision (SemiJoin _ left right l r _) = hasDivision left || hasDivision right || planHasDivision l || planHasDivision r
planHasDivision (Compute items x) = any (hasDivision . snd) items || planHasDivision x
planHasDivision (Project _ x) = planHasDivision x
planHasDivision (Distinct x) = planHasDivision x
planHasDivision (Sort _ x) = planHasDivision x
planHasDivision (BoundSort items x) = any (hasDivision . fst) items || planHasDivision x
planHasDivision (Limit _ x) = planHasDivision x
planHasDivision (Derived _ _ x) = planHasDivision x
planHasDivision _ = False

-- | 是否要全部列
needsAll :: [String] -> Bool
needsAll = elem allColumns

-- | 叶子算子的投影下推
pushProjectLeaf :: Database -> [String] -> RelOp -> RelOp
pushProjectLeaf db need leaf
    | needsAll need = leaf
    | otherwise = case requiredColumns layout layout need of
        Just columns | not (all (`elem` columns) (relOpCols db leaf)) -> Project (nub columns) leaf
        _ -> leaf
  where
    layout = relOpLayout db [] leaf

-- | 仅对未绑定计划执行投影下推
pushProject :: Database -> [String] -> RelOp -> RelOp
pushProject db need op
    | hasBoundPlanColumns op = op
    | otherwise = pushProjectUnbound db need op

-- | 在未绑定算子树中传递所需列
pushProjectUnbound :: Database -> [String] -> RelOp -> RelOp
pushProjectUnbound _ _ Unit = Unit
pushProjectUnbound db need (BoundSort items x) =
    BoundSort items (pushProjectUnbound db (need ++ concatMap (colsInExpr . fst) items) x)
pushProjectUnbound _ _ op@BoundAggregate{} = op
pushProjectUnbound db _ (Compute items x) = Compute items (pushProjectUnbound db (concatMap (colsInExpr . snd) items) x)
pushProjectUnbound db _ (Aggregate keys aggs x) =
    Aggregate keys aggs (pushProjectUnbound db (keys ++ concatMap (colsInExpr . snd) aggs) x)
pushProjectUnbound db _ (Project cols x) = case pushProjectUnbound db cols x of
    Project cols' y | cols' == cols -> Project cols y
    other -> Project cols other
pushProjectUnbound db need (Filter p x) = Filter p (pushProjectUnbound db (need ++ colsInExpr p) x)
pushProjectUnbound db _ (Distinct x) = Distinct (pushProjectUnbound db (relOpCols db x) x)
pushProjectUnbound db need (Sort spec x) = Sort spec (pushProjectUnbound db (need ++ map fst spec) x)
pushProjectUnbound db need (Limit n x) = Limit n (pushProjectUnbound db need x)
pushProjectUnbound db need (SemiJoin kind left right l r query) =
    SemiJoin
        kind
        left
        right
        (pushProjectUnbound db (need ++ colsInExpr left) l)
        (pushProjectUnbound db (colsInExpr right) r)
        query
pushProjectUnbound db need (Join kind l r c)
    | needsAll need = Join kind (pushProjectUnbound db need l) (pushProjectUnbound db need r) c
    | otherwise =
        let tot = need ++ colsInExpr c
            lCols = relOpLayout db [0] l
            rCols = relOpLayout db [1] r
            layout = lCols ++ rCols
            lNeed = fromMaybe ["*"] (requiredColumns layout lCols tot)
            rNeed = fromMaybe ["*"] (requiredColumns layout rCols tot)
         in Join kind (pushProjectUnbound db lNeed l) (pushProjectUnbound db rNeed r) c
pushProjectUnbound db need leaf@(Scan a t _)
    | needsAll need = leaf
    | all (`elem` need) (relOpCols db leaf) = leaf
    | otherwise = case requiredColumns layout physical need of
        Just columns -> Scan a t (Just (nub columns))
        Nothing -> leaf
  where
    layout = relOpLayout db [] (Scan a t Nothing)
    physical = [(cid, unqualify a name) | (cid, name) <- layout]
pushProjectUnbound db need (Derived mode a x)
    | mode == Materialized || needsAll need || all (`elem` wanted) (relOpCols db x) = Derived mode a (pushProjectUnbound db ["*"] x)
    | otherwise = Derived mode a (Project wanted (pushProjectUnbound db wanted x))
  where
    layout = relOpLayout db [] (Derived mode a x)
    wanted = nub (maybe (relOpCols db x) (map (unqualify a)) (requiredColumns layout layout need))
pushProjectUnbound db need leaf@(Lookup{}) = pushProjectLeaf db need leaf
pushProjectUnbound db need leaf@(Range{}) = pushProjectLeaf db need leaf

-- | 折一个表达式节点
foldNode :: Expr -> Expr
foldNode e
    | null (colsInExpr e) = case evalExpr e [] of
        Right VNull -> LitNull
        Right (VInt n) -> LitInt n
        Right (VDecimal n) -> LitDecimal n
        Right (VFloat d) -> LitFloat d
        Right (VStr s) -> LitStr s
        Right (VEnum name labels label) -> EnumLiteral (CEnum name labels) label
        Right (VBool b) -> LitBool b
        Right (VRuntime tid value) -> RuntimeLiteral tid value
        Left _ -> e
    | otherwise = e

-- | 自底向上折整棵表达式
foldConstants :: Expr -> Expr
foldConstants (Add a b) = foldNode (Add (foldConstants a) (foldConstants b))
foldConstants (Sub a b) = foldNode (Sub (foldConstants a) (foldConstants b))
foldConstants (Mul a b) = foldNode (Mul (foldConstants a) (foldConstants b))
foldConstants (Div a b) = foldNode (Div (foldConstants a) (foldConstants b))
foldConstants (Cast ty a) = foldNode (Cast ty (foldConstants a))
foldConstants (Neg a) = foldNode (Neg (foldConstants a))
foldConstants (BoundConstruct tid arguments) = BoundConstruct tid (map foldConstants arguments)
foldConstants (BoundFunction fid tid arguments) = foldNode (BoundFunction fid tid (map foldConstants arguments))
foldConstants (Gt a b) = foldNode (Gt (foldConstants a) (foldConstants b))
foldConstants (Lt a b) = foldNode (Lt (foldConstants a) (foldConstants b))
foldConstants (Eq a b) = foldNode (Eq (foldConstants a) (foldConstants b))
foldConstants (GtE a b) = foldNode (GtE (foldConstants a) (foldConstants b))
foldConstants (LtE a b) = foldNode (LtE (foldConstants a) (foldConstants b))
foldConstants (NotEq a b) = foldNode (NotEq (foldConstants a) (foldConstants b))
foldConstants (QuantCmp op a sq q) = QuantCmp op (foldConstants a) sq q
foldConstants (And a b) = foldNode (And (foldConstants a) (foldConstants b))
foldConstants (Or a b) = foldNode (Or (foldConstants a) (foldConstants b))
foldConstants e = e

-- | 点查值不值得改写；没有统计就按老规矩改
worthLookup :: Database -> String -> String -> Value -> Bool
worthLookup db t col value = case tableMetaOf db t of
    Nothing -> True
    Just m -> indexCheaper m col (pointRows m col value)

-- | 范围扫描值不值得改写；没有统计就按老规矩改
worthRange :: Database -> String -> String -> Maybe (Value, Bool) -> Maybe (Value, Bool) -> Bool
worthRange db t col lo hi = case tableMetaOf db t of
    Nothing -> True
    Just m -> indexCheaper m col (rangeRows m col lo hi)

-- | 将独立 IN 或简单等值 EXISTS 变为半连接
semiJoin :: Database -> Expr -> RelOp -> Maybe RelOp
semiJoin db (InSub left query negated) source
    | null (subqueryRefs query)
    , safeKey left
    , Right right <- translate (subqueryStatement query)
    , [column] <- relOpCols db right
    , column /= "*" =
        Just (SemiJoin (if negated then NotIn else Matching) left (Col column) source right (Just (subqueryStatement query)))
semiJoin db (ExistsSub query negated) source
    | [reference] <- subqueryRefs query
    , Select items (FromTable alias table) (Just predicate) [] Nothing [] Nothing <- subqueryStatement query
    , let scan = Scan alias table Nothing
          columns = relOpCols db scan
    , all (localProjection columns . snd) items
    , ([Eq (Col a) (Col b)], local) <- partition (elem reference . colsInExpr) (splitConj predicate)
    , all (localFilter columns) local
    , Just column <- localKey columns reference a b
    , let physical = if reference `elem` relOpCols db source then reference else reverse (takeWhile (/= '.') (reverse reference))
    , Right (_, key) <- resolveColumnIdentity (relOpLayout db [] source) physical =
        Just
            ( SemiJoin
                (if negated then NonMatching else Matching)
                (Col key)
                (Col "$semikey")
                source
                (Compute [("$semikey", Col column)] (applyFilters local scan))
                Nothing
            )
semiJoin _ _ _ = Nothing

-- | 只提前计算无外层依赖且不会报错的条件
localFilter :: [String] -> Expr -> Bool
localFilter columns predicate =
    not (hasDivision predicate || hasSubquery predicate)
        && columnsWithin layout (map fst layout) (colsInExpr predicate)
  where
    layout = columnLayout columns

-- | 只允许无求值错误的左键
safeKey :: Expr -> Bool
safeKey Col{} = True
safeKey LitNull = True
safeKey LitInt{} = True
safeKey LitDecimal{} = True
safeKey LitFloat{} = True
safeKey LitStr{} = True
safeKey EnumLiteral{} = True
safeKey LitBool{} = True
safeKey _ = False

-- | 投影仅保留当前来源的普通列
localProjection :: [String] -> Expr -> Bool
localProjection columns (Col column) = columnsWithin layout (map fst layout) [column]
  where
    layout = columnLayout columns
localProjection _ expression = safeKey expression && null (colsInExpr expression)

-- | 提取与唯一外层引用比较的本地列
localKey :: [String] -> String -> String -> String -> Maybe String
localKey columns reference a b
    | a == reference, Right (_, key) <- resolveColumnIdentity layout b, b /= reference = Just key
    | b == reference, Right (_, key) <- resolveColumnIdentity layout a, a /= reference = Just key
    | otherwise = Nothing
  where
    layout = columnLayout columns

-- | 解析扫描列身份后选择点查或范围扫描
scanAccess :: Database -> Maybe String -> String -> Expr -> Maybe RelOp
scanAccess db alias table predicate = do
    (column, lower, upper) <- scanBounds db alias table predicate
    -- 旧整数索引未记录带小数的行，不能用于十进制区间。
    let scale = lookup table db >>= lookup column . tableCols >>= decimalScale . columnType
    guard (isNothing scale)
    case (predicate, lower) of
        (Eq{}, Just (value, _)) -> do
            guard (worthLookup db table column value)
            Just (Lookup alias table column value)
        _ -> do
            guard (worthRange db table column lower upper)
            Just (Range alias table column lower upper)

-- | 按列身份提取单列等值或开闭区间
scanBounds :: Database -> Maybe String -> String -> Expr -> Maybe (String, Maybe (Value, Bool), Maybe (Value, Bool))
scanBounds db alias table predicate = case predicate of
    Eq ref literal -> do
        column <- scanColumn ref
        value <- case literal of
            EnumLiteral{} -> either (const Nothing) Just (evalExpr literal [])
            _ -> constant literal
        let edge = Just (value, True)
        Just (column, edge, edge)
    And left right -> do
        (column, Just lower, Nothing) <- rangeAtom left
        (other, Nothing, Just upper) <- rangeAtom right
        guard (column == other && sameKind (fst lower) (fst upper))
        Just (column, Just lower, Just upper)
    _ -> rangeAtom predicate
  where
    layout = relOpLayout db [] (Scan alias table Nothing)
    -- | 复核名称或槽位对应的物理列
    scanColumn ref = do
        name <- case ref of
            Col key -> Just key
            ColumnSlot _ key -> Just key
            _ -> Nothing
        (_, key) <- either (const Nothing) Just (resolveColumnIdentity layout name)
        Just (unqualify alias key)
    -- | 负号沿用表达式求值规则
    constant (LitInt number) = Just (VInt number)
    constant (LitStr string) = Just (VStr string)
    constant negative@(Neg LitInt{}) = either (const Nothing) Just (evalExpr negative [])
    constant _ = Nothing
    -- | 提取单个开闭区间边界
    rangeAtom (Gt ref value) = bound ref value False True
    rangeAtom (GtE ref value) = bound ref value True True
    rangeAtom (Lt ref value) = bound ref value False False
    rangeAtom (LtE ref value) = bound ref value True False
    rangeAtom _ = Nothing
    -- | 合成单侧边界
    bound ref literal inclusive lower = do
        column <- scanColumn ref
        value <- constant literal
        let edge = Just (value, inclusive)
        Just (column, if lower then edge else Nothing, if lower then Nothing else edge)
    -- | 防止异类常量被合并
    sameKind VInt{} VInt{} = True
    sameKind VStr{} VStr{} = True
    sameKind _ _ = False

-- | 单节点重写
rewriteNode :: Database -> RelOp -> RelOp
rewriteNode db (Filter expression source)
    | Just joined <- semiJoin db expression source = joined
rewriteNode db (Filter predicate (Scan alias table Nothing))
    | Just access <- scanAccess db alias table predicate = access
rewriteNode db (Filter p (Join kind l r c))
    | not (hasDivision p || planHasDivision (Join kind l r c)) =
        case kind of
            InnerJoin -> pushJoin db p l r c
            LeftJoin -> pushLeftJoin db p l r c
rewriteNode db (Filter p x) = case foldConstants p of
    LitBool True -> x
    p' -> pushOne db (Filter p' x)
rewriteNode _ (Project ["*"] x) = x
rewriteNode _ (Compute items x) = Compute [(label, foldConstants e) | (label, e) <- items] x
rewriteNode db op = pushOne db op

-- | 自底向上遍历一次
optimizeRelOp :: Database -> RelOp -> RelOp
optimizeRelOp db = rewriteNode db . descend
  where
    -- \| 先递归处理子算子
    descend (Filter p x) = Filter p (optimizeRelOp db x)
    descend (Project cols x) = Project cols (optimizeRelOp db x)
    descend (Compute items x) = Compute items (optimizeRelOp db x)
    descend (Aggregate keys aggs x) = Aggregate keys aggs (optimizeRelOp db x)
    descend (Distinct x) = Distinct (optimizeRelOp db x)
    descend (Sort spec x) = Sort spec (optimizeRelOp db x)
    descend (BoundSort spec x) = BoundSort spec (optimizeRelOp db x)
    descend (Limit n x) = Limit n (optimizeRelOp db x)
    descend (Join kind l r c) = Join kind (optimizeRelOp db l) (optimizeRelOp db r) c
    descend (SemiJoin kind left right l r query) = SemiJoin kind left right (optimizeRelOp db l) (optimizeRelOp db r) query
    descend (Derived mode a x) = Derived mode a (optimizeRelOp db x)
    descend x = x

-- | 反复跑到不动点
optimizePredicates :: Database -> RelOp -> RelOp
optimizePredicates db op =
    let op' = optimizeRelOp db op
     in if op' == op then op else optimizePredicates db op'

-- | 优化总入口
optimize :: Database -> RelOp -> RelOp
optimize db op
    | hasBoundPlanColumns op = op
    | otherwise = pushProject db ["*"] (reorderJoins db (optimizePredicates db op))

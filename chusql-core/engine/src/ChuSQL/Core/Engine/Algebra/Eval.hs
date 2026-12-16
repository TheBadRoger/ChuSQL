{-# LANGUAGE TupleSections #-}

module ChuSQL.Core.Engine.Algebra.Eval (evalRelOp, evalRelOpM, evalRelOpWithBudgetM, evalExprM, evalCondForRowM) where

import ChuSQL.Core.Engine.Algebra.Budget (charge, chargeRows, defaultQueryMemoryBytes, rowBytes, textBytes, valueBytes)
import ChuSQL.Core.Engine.Algebra.Cost (tableMetaOf)
import ChuSQL.Core.Engine.Algebra.Expr (evalCondForRow, evalExpr, hasSubquery, quantifiedCompare, subqueryColumns, subquerySlotsIn)
import ChuSQL.Core.Engine.Algebra.Op
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Algebra.Sort (RowOrdering)
import ChuSQL.Core.Engine.Builtin (aggregateArg, builtinOfExpr, inValues, invokeBuiltinOn, unsupportedAggregate)
import ChuSQL.Core.Engine.Runtime.Relation (bindOptimizedRelOp, orderRow)
import ChuSQL.Core.Engine.Storage (IndexResult (..), MonadStorage (..))
import ChuSQL.Core.Engine.Storage.Memory (runMemoryStorage)
import ChuSQL.Core.Engine.Syntax.AST (Expr (..), JoinKind (..), Materialization (..), Subquery (..))
import ChuSQL.Core.Model
import Control.Monad (filterM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, gets, modify')
import Data.Bifunctor (first)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.List (nub)

-- 执行：按算子树算出结果行，外层行供相关子查询引用。

-- 常驻缓存和仍在使用的输入从同一份查询预算扣减。
data Workspace = Workspace
    { remainingBytes :: !Int
    , materialized :: !(HM.HashMap String [Row])
    }

type Execution m a = StateT Workspace m a

-- | 逐行核对工作区，避免生成完整的超限结果
checkedRows :: Int -> String -> [Row] -> Either String [Row]
checkedRows budget stage rows = rows <$ chargeRows stage budget rows

-- | 执行子树时保留父算子仍在使用的行
withInput :: (Monad m) => [Row] -> Execution m (Either String a) -> Execution m (Either String a)
withInput rows action = do
    budget <- gets remainingBytes
    case chargeRows "operator input" budget rows of
        Left err -> pure (Left err)
        Right free -> do
            modify' (\s -> s{remainingBytes = free})
            result <- action
            modify' (\s -> s{remainingBytes = remainingBytes s + (budget - free)})
            pure result

-- | 首次使用时计入缓存键和结果，命中不重复扣减
materialize :: (Monad m) => String -> Execution m (Either String [Row]) -> Execution m (Either String [Row])
materialize key action = do
    cached <- gets (HM.lookup key . materialized)
    case cached of
        Just rows -> pure (Right rows)
        Nothing -> do
            result <- action
            budget <- gets remainingBytes
            case result >>= (\rows -> do
                free <- charge "subquery key" budget (64 + textBytes key)
                rest <- chargeRows "subquery cache" free rows
                Right (rows, rest)) of
                Left err -> pure (Left err)
                Right (rows, rest) -> do
                    modify' (Workspace rest . HM.insert key rows . materialized)
                    pure (Right rows)

-- | 只保留清单里的列，顺序照清单
project :: [String] -> Row -> Row
project ["*"] row = row
project cs row = [(c, v) | c <- cs, Just v <- [lookup c row]]

-- | 给列名加别名前缀
addPrefix :: Maybe String -> Row -> Row
addPrefix mAlias = map (first (qualify mAlias))

-- | 给一批行加别名前缀
prefixRows :: Maybe String -> [Row] -> [Row]
prefixRows mAlias = map (addPrefix mAlias)

-- | 值 → 字面量
valueLiteral :: Value -> Expr
valueLiteral (VInt n) = LitInt n
valueLiteral (VDecimal n) = LitDecimal n
valueLiteral (VFloat d) = LitFloat d
valueLiteral (VStr s) = LitStr s
valueLiteral (VEnum name labels label) = EnumLiteral (CEnum name labels) label
valueLiteral (VBool b) = LitBool b
valueLiteral (VRuntime tid value) = RuntimeLiteral tid value
valueLiteral VNull = LitNull

-- | 点查退化成扫描时用的条件
lookupCondition :: Maybe String -> String -> Value -> Expr
lookupCondition mAlias col k = Eq (Col (qualify mAlias col)) (valueLiteral k)

-- | 范围扫描退化成扫描时用的条件（闭端写成 > 或 = 的并）
rangeCondition :: Maybe String -> String -> Maybe (Value, Bool) -> Maybe (Value, Bool) -> Expr
rangeCondition mAlias col lo hi = case (lo, hi) of
    (Just l, Just h) -> And (bound Gt l) (bound Lt h)
    (Just l, Nothing) -> bound Gt l
    (Nothing, Just h) -> bound Lt h
    (Nothing, Nothing) -> LitBool True
  where
    c = Col (qualify mAlias col)
    -- \| 一个端点的比较，闭端再加上等号
    bound rel (v, inclusive)
        | inclusive = Or (rel c (valueLiteral v)) (Eq c (valueLiteral v))
        | otherwise = rel c (valueLiteral v)

-- | 一批行的列名（空批给空清单）
rowsCols :: [Row] -> [String]
rowsCols (r : _) = map fst r
rowsCols [] = []

-- | 参与等值匹配的键：NULL 不参与，整值浮点归一
joinKey :: Value -> Maybe Value
joinKey VNull = Nothing
joinKey v = Just (canonicalValue v)

-- | 取一行的连接键
joinKeyOf :: String -> Row -> Maybe Value
joinKeyOf c row = lookup c row >>= joinKey

-- | 等值连接的两侧列名
data EquiKeys = EquiKeys
    { ekLeft :: String
    , ekRight :: String
    }

-- | 认出 a = b 这种两列等值条件，并且能分清谁在左谁在右
equiKeys :: [String] -> [String] -> Expr -> Maybe EquiKeys
equiKeys lcols rcols (Eq left right)
    | Just a <- columnName left
    , Just b <- columnName right
    , a /= b
    , a `elem` lcols
    , b `elem` rcols =
        Just (EquiKeys a b)
    | Just a <- columnName left
    , Just b <- columnName right
    , a /= b
    , b `elem` lcols
    , a `elem` rcols =
        Just (EquiKeys b a)
equiKeys _ _ _ = Nothing

-- | 提取执行列的诊断名称
columnName :: Expr -> Maybe String
columnName (Col name) = Just name
columnName (ColumnSlot _ name) = Just name
columnName _ = Nothing

-- | 在存储边界按输入布局排列行
orderedRows :: [String] -> [Row] -> Either String [Row]
orderedRows columns = mapM (orderRow columns)

-- | 连接两批行：等值键走哈希，否则嵌套循环
joinRowsIn ::
    (MonadStorage m) =>
    Database ->
    Row ->
    JoinKind ->
    [String] ->
    Expr ->
    [Row] ->
    [Row] ->
    Execution m (Either String [Row])
joinRowsIn db outer kind rcols cond lrows rrows =
    case equiKeys (rowsCols lrows) rcols cond of
        Just ks -> pure (Right (hashJoin kind ks ncols lrows rrows))
        Nothing -> filterPairsM db outer kind ncols cond lrows rrows
  where
    -- 右表为空时行上没有列名，用算子推导出来的列名补 NULL
    ncols = if null rrows then rcols else rowsCols rrows

-- | 哈希判定存在性，仅输出原始左行
semiRows :: SemiKind -> Expr -> Expr -> Row -> [Row] -> [Row] -> Either String [Row]
semiRows kind left right outer leftRows rightRows = do
    values <- mapM (evalExpr right . (++ outer)) rightRows
    let keys = HS.fromList [canonicalValue value | value <- values, value /= VNull]
        hasNull = VNull `elem` values
        hashSafe = all safeNumber values
        -- \| NULL 与数值边界沿用表达式比较规则
        keep row = do
            value <- evalExpr left (row ++ outer)
            if value == VNull
                then Right (kind == NonMatching || kind == NotIn && null values)
                else
                    if hashSafe && safeNumber value
                        then
                            let found = HS.member (canonicalValue value) keys
                             in Right
                                    ( case kind of
                                        Matching -> found
                                        NonMatching -> not found
                                        NotIn -> not found && not hasNull
                                    )
                        else do
                            result <- inValues value values
                            Right
                                ( case kind of
                                    Matching -> result == VBool True
                                    NonMatching -> result /= VBool True
                                    NotIn -> result == VBool False
                                )
    filterM keep leftRows
  where
    -- \| 大数混合比较退回既有逐值语义
    safeNumber (VInt value) = abs (toInteger value) <= 9007199254740992
    safeNumber (VFloat value) = abs value <= 9007199254740992
    safeNumber _ = True

-- | 左连接配不上的左行补 NULL，内连接丢弃
unmatched :: JoinKind -> Row -> [String] -> [Row]
unmatched InnerJoin _ _ = []
unmatched LeftJoin l cols = [l ++ [(c, VNull) | c <- cols]]

-- | 哈希连接，输出顺序同嵌套循环
hashJoin :: JoinKind -> EquiKeys -> [String] -> [Row] -> [Row] -> [Row]
hashJoin kind ks ncols lrows rrows = concatMap probe lrows
  where
    -- 先头插再逐桶反转，避免重复键尾插的平方开销并保持右行顺序。
    buckets = HM.map reverse (HM.fromListWith (++) [(v, [r]) | r <- rrows, Just v <- [joinKeyOf (ekRight ks) r]])
    -- \| 拿左行的键去桶里找
    probe l =
        let miss = case kind of
                InnerJoin -> []
                LeftJoin -> [l ++ nullRow]
         in case joinKeyOf (ekLeft ks) l of
                Nothing -> miss
                Just v -> case HM.lookupDefault [] v buckets of
                    [] -> miss
                    rs -> [l ++ r | r <- rs]
    nullRow = [(c, VNull) | c <- ncols]

-- | 把两边的行按条件配对（边配边筛，不先建整张积表）
filterPairsM ::
    (MonadStorage m) =>
    Database ->
    Row ->
    JoinKind ->
    [String] ->
    Expr ->
    [Row] ->
    [Row] ->
    Execution m (Either String [Row])
filterPairsM db outer kind ncols cond lrows rrows = go 0 lrows [] HM.empty
  where
    refs = subquerySlotsIn cond
    -- \| 逐左行配对，左连接没配上就补 NULL
    go _ [] acc _ = pure (Right (reverse acc))
    go used (l : ls) acc cache = keep used l ls rrows False acc cache
    -- | 每个匹配立即计量，避免先构造整张积表
    keep used l ls [] matched acc cache
        | kind == LeftJoin && not matched = emit used (l ++ nullRow) (\next row -> go next ls (row : acc) cache)
        | otherwise = go used ls acc cache
    keep used l ls (r : rs) matched acc cache = do
        let env = l ++ r ++ outer
        case bindingKey refs env of
            Left err -> pure (Left err)
            Right key -> do
                resolved <- case HM.lookup key cache of
                    Just expression -> pure (Right expression)
                    Nothing -> substSubqueries db cond env
                case resolved of
                    Left err -> pure (Left err)
                    Right expression -> do
                        let cached = HM.insert key expression cache
                        case evalCondForRow expression env of
                            Left err -> pure (Left err)
                            Right False -> keep used l ls rs matched acc cached
                            Right True -> emit used (l ++ r) (\next row -> keep next l ls rs True (row : acc) cached)
    -- | 扣除仍被子查询缓存占用的空间
    emit used row continue = do
        free <- gets remainingBytes
        case charge "join result" (free - used) (rowBytes row) of
            Left err -> pure (Left err)
            Right rest -> continue (free - rest) row
    nullRow = [(c, VNull) | c <- ncols]

-- | 索引连接：右表是裸 Scan 时逐左行点查
probeIndexJoin ::
    (MonadStorage m) =>
    Database ->
    Row ->
    JoinKind ->
    Maybe String ->
    String ->
    EquiKeys ->
    [String] ->
    Expr ->
    Row ->
    Execution m (Either String (Maybe [Row]))
probeIndexJoin db outer kind mAlias t ks rcols cond l = case lookup (ekLeft ks) l of
    Nothing -> pure (Right (Just (unmatched kind l rcols)))
    Just k
        | not (indexSafe db t (unqualify mAlias (ekRight ks)) k) -> pure (Right Nothing)
        | otherwise -> do
            res <- lift (lookupByColumn t (unqualify mAlias (ekRight ks)) k)
            case res of
                Left e -> pure (Left e)
                Right NoIndex -> pure (Right Nothing)
                Right (IndexRows rows) -> do
                    case orderedRows rcols (prefixRows mAlias (restoreNumbers db t rows)) of
                        Left err -> pure (Left err)
                        Right ordered -> fmap (fmap Just) (joinRowsIn db outer kind rcols cond [l] ordered)

-- | 仅用已支持且无浮点歧义的索引键
indexSafe :: Database -> String -> String -> Value -> Bool
indexSafe db t col k = case lookupTable db t of
    Left _ -> False
    Right tbl -> case lookup col (tableCols tbl) of
        Nothing -> False
        Just c -> scalarKey k && not (floatType (columnType c)) && not (floatValue k)
  where
    -- \| 只有已实现编码的键可以点查
    scalarKey VInt{} = True
    scalarKey VStr{} = True
    scalarKey _ = False

-- | 是不是浮点列类型
floatType :: ColumnType -> Bool
floatType CFloat = True
floatType CDouble = True
floatType (CDecimal _ _) = True
floatType (CDomain _ base) = floatType base
floatType _ = False

-- | 是不是浮点值
floatValue :: Value -> Bool
floatValue (VFloat _) = True
floatValue _ = False

-- | 分组键的值
groupKey :: Row -> [Expr] -> Row -> Either String [Value]
groupKey outer keys row = mapM (\key -> evalExpr key (row ++ outer)) keys

-- | 分组内逐行累积，保留分组首次出现的顺序
groupRows :: Int -> Row -> [Expr] -> Int -> (Row -> a -> a) -> a -> [Row] -> Either String [([Value], a)]
groupRows budget outer keys extra add initial rows = go budget rows HM.empty []
  where
    -- | 首行计入组头，后续按累积状态的增量计费
    go _ [] acc order = Right [(k, HM.lookupDefault initial k acc) | k <- reverse order]
    go free (r : rs) acc order = do
        k <- groupKey outer keys r
        case HM.lookup k acc of
            Nothing -> do
                next <- charge "group by" free (foldl' (\n v -> n + 24 + valueBytes v) 128 k)
                go next rs (HM.insert k (add r initial) acc) (k : order)
            Just old -> do
                next <- charge "group by" free extra
                go next rs (HM.insert k (add r old) acc) order

-- | 一个聚合算子在一组行上的结果，统一走内置函数权威
evalAgg :: Row -> Expr -> [Row] -> Either String Value
evalAgg outer agg rows = case builtinOfExpr agg of
    Nothing -> Left unsupportedAggregate
    Just builtin -> invokeBuiltinOn builtin (length rows) evaluate rows
  where
    -- | COUNT(*) 无参数，其他聚合逐行取值
    evaluate row = maybe (Right VNull) (\expr -> evalExpr expr (row ++ outer)) (aggregateArg agg)

-- | 一组的输出行：分组列 + 各聚合值
oneGroup :: Row -> [String] -> [(String, Expr)] -> ([Value], [Row]) -> Either String Row
oneGroup outer keys aggs (keyValues, rows) = do
    values <- mapM (\(_, e) -> evalAgg outer e rows) aggs
    Right (zip keys keyValues ++ zip (map fst aggs) values)

-- | 分组求值：没有分组列时，即使没有行也要出一行
evalAggregate :: Int -> Row -> [(String, Expr)] -> [(String, Expr)] -> [Row] -> Either String [Row]
evalAggregate budget outer keys aggs rows = do
    free <- chargeRows "aggregate input" budget rows
    case (keys, aggs) of
        ([], _) -> oneGroup outer [] aggs ([], rows) >>= checkedRows budget "computed rows" . pure
        (_, [(label, CountAll)]) -> do
            groups <- groupRows free outer (map snd keys) 0 (const (+ 1)) 0 rows
            -- | COUNT(*) 只需要每组的行数
            let counted (values, n) = zip names values ++ [(label, VInt n)]
            checkedRows budget "computed rows" (map counted groups)
        _ -> do
            groups <- groupRows free outer (map snd keys) 32 (:) [] rows
            -- | 一般聚合保持组内参数的原始求值顺序
            let evaluate (values, members) = oneGroup outer names aggs (values, reverse members)
            rowsLimited budget maxBound (fmap Just . evaluate) groups
  where
    names = map fst keys

-- | 绑定键：子查询引用的外层列在这一行上的取值
bindingKey :: [Expr] -> Row -> Either String String
bindingKey refs env = show <$> mapM (\reference -> (,) reference <$> bindingReferenceValue reference env) refs

-- | 按已绑定槽位取值，原始计划保留名称入口
bindingReferenceValue :: Expr -> Row -> Either String Value
bindingReferenceValue (Col name) env = case bindingValue name env of
    Just value -> Right value
    Nothing -> Left ("unknown outer column: " ++ name)
bindingReferenceValue expression env = evalExpr expression env

-- | 查已解析外层引用对应的物理列值
bindingValue :: String -> Row -> Maybe Value
bindingValue column env = case lookup column env of
    Just value -> Just value
    Nothing | '.' `elem` column -> lookup (reverse (takeWhile (/= '.') (reverse column))) [(key, value) | (key, value) <- env, '.' `notElem` key]
    Nothing -> Nothing

-- | 每个绑定留第一行当样本，去掉重复绑定
bindingSamples :: Int -> [Expr] -> Row -> [Row] -> Either String (Int, [(String, Row)])
bindingSamples budget refs outer rows = go budget rows HM.empty []
  where
    -- | 只为首次出现的绑定保留样本
    go free [] _ acc = Right (free, reverse acc)
    go free (r : rs) seen acc = do
        let env = r ++ outer
        k <- bindingKey refs env
        case HM.lookup k seen of
            Just _ -> go free rs seen acc
            Nothing -> do
                next <- charge "subquery bindings" free (128 + textBytes k)
                go next rs (HM.insert k () seen) ((k, env) : acc)

-- | 每个绑定只换一次子查询，得到绑定到表达式的表
bindingsTableM ::
    (MonadStorage m) =>
    Database ->
    Row ->
    [Expr] ->
    [Row] ->
    Execution m (Either String (HM.HashMap String [Expr]))
bindingsTableM db outer exprs rows = withInput rows $ do
    budget <- gets remainingBytes
    case bindingSamples budget refs outer rows of
        Left err -> pure (Left err)
        Right (free, samples) -> do
            modify' (\s -> s{remainingBytes = free})
            result <- build HM.empty samples
            modify' (\s -> s{remainingBytes = remainingBytes s + (budget - free)})
            pure result
  where
    refs = nub (concatMap subquerySlotsIn exprs)
    -- | 任一绑定失败后不再物化后续子查询
    build table [] = pure (Right table)
    build table ((key, env) : rest) = do
        es <- mapM (\e -> substSubqueries db e env) exprs
        case sequence es of
            Left err -> pure (Left err)
            Right values -> build (HM.insert key values table) rest

-- | 取这一行绑定换好的表达式；没有这个绑定就是内部错误
boundExprs :: [Expr] -> Row -> HM.HashMap String [Expr] -> Either String [Expr]
boundExprs refs env table = do
    key <- bindingKey refs env
    case HM.lookup key table of
        Just es -> Right es
        Nothing -> Left "subquery binding is missing"

-- | 取这一行绑定换好的唯一表达式
boundExpr :: [Expr] -> Row -> HM.HashMap String [Expr] -> Either String Expr
boundExpr refs env table = do
    expressions <- boundExprs refs env table
    case expressions of
        [x] -> Right x
        _ -> Left "subquery binding is missing"

-- | 无子查询的投影直接计算每个值
computeRow :: Row -> [(String, Expr)] -> Row -> Either String Row
computeRow outer items row = mapM compute items
  where
    env = row ++ outer
    -- \| 按声明顺序求值并保留输出名
    compute (label, expression) = (label,) <$> evalExpr expression env

-- | 校验全部输入，仅保留 LIMIT 所需的过滤或投影行
rowsLimited :: Int -> Int -> (a -> Either String (Maybe Row)) -> [a] -> Either String [Row]
rowsLimited budget limit transform = go budget (max 0 limit) []
  where
    -- | 截断后继续检查错误，避免隐藏后续求值失败
    go _ _ kept [] = Right (reverse kept)
    go free remaining kept (row : rest) = do
        result <- transform row
        case result of
            Just computed | remaining > 0 -> do
                next <- charge "computed rows" free (rowBytes computed)
                go next (remaining - 1) (computed : kept) rest
            _ -> go free remaining kept rest

-- | 表达式求值（先把子查询求成字面量）
evalExprM :: (MonadStorage m) => Database -> Expr -> Row -> m (Either String Value)
evalExprM db e env = evalStateT (evalExprIn db e env) (Workspace defaultQueryMemoryBytes HM.empty)

-- | 在当前执行中求值并共享子查询物化
evalExprIn :: (MonadStorage m) => Database -> Expr -> Row -> Execution m (Either String Value)
evalExprIn db e env = do
    e' <- substSubqueries db e env
    pure (e' >>= \x -> evalExpr x env)

-- | 条件求值（先把子查询求成字面量）
evalCondForRowM :: (MonadStorage m) => Database -> Expr -> Row -> m (Either String Bool)
evalCondForRowM db e env = evalStateT (evalCondIn db e env) (Workspace defaultQueryMemoryBytes HM.empty)

-- | 在当前执行中判定条件并共享物化
evalCondIn :: (MonadStorage m) => Database -> Expr -> Row -> Execution m (Either String Bool)
evalCondIn db e env = do
    e' <- substSubqueries db e env
    pure (e' >>= \x -> evalCondForRow x env)

-- | 子查询结果里唯一那一列的值
rowValue :: Row -> Either String Value
rowValue [(_, v)] = Right v
rowValue _ = Left "subquery must return exactly one column"

-- | 标量子查询：0 行给 NULL，多行报错
scalarResult :: Either String [Row] -> Either String Expr
scalarResult rows = do
    rs <- rows
    case rs of
        [] -> Right LitNull
        [r] -> valueLiteral <$> rowValue r
        _ -> Left "scalar subquery returned more than one row"

-- | 把子查询求值成字面量；子查询的错直接往上传
substSubqueries :: (MonadStorage m) => Database -> Expr -> Row -> Execution m (Either String Expr)
substSubqueries db e env = case e of
    Construct tid arguments -> do
        bound <- mapM (\argument -> substSubqueries db argument env) arguments
        pure (Construct tid <$> sequence bound)
    BoundConstruct tid arguments -> do
        bound <- mapM (\argument -> substSubqueries db argument env) arguments
        pure (BoundConstruct tid <$> sequence bound)
    FunctionCall name arguments -> do
        bound <- mapM (\argument -> substSubqueries db argument env) arguments
        pure (FunctionCall name <$> sequence bound)
    BoundFunction fid tid arguments -> do
        bound <- mapM (\argument -> substSubqueries db argument env) arguments
        pure (BoundFunction fid tid <$> sequence bound)
    ScalarSub sq -> scalarResult <$> runSubqueryRows db sq env
    InSub a sq negated -> do
        lhs <- substSubqueries db a env
        rows <- runSubqueryRows db sq env
        pure
            ( do
                a' <- lhs
                rs <- rows
                vs <- mapM rowValue rs
                Right (InList a' (map valueLiteral vs) negated)
            )
    ExistsSub sq negated -> do
        rows <- runSubqueryRows db sq env
        pure (fmap (\rs -> LitBool (if negated then null rs else not (null rs))) rows)
    QuantCmp op a sq q -> do
        lhs <- substSubqueries db a env
        rows <- runSubqueryRows db sq env
        pure
            ( do
                a' <- lhs
                rs <- rows
                vs <- mapM rowValue rs
                Right (quantifiedCompare op a' (map valueLiteral vs) q)
            )
    InList a es negated -> do
        lhs <- substSubqueries db a env
        es' <- mapM (\x -> substSubqueries db x env) es
        pure
            ( do
                a' <- lhs
                items <- sequence es'
                Right (InList a' items negated)
            )
    Add a b -> bin Add a b
    Sub a b -> bin Sub a b
    Mul a b -> bin Mul a b
    Div a b -> bin Div a b
    Cast ty a -> un (Cast ty) a
    Neg a -> un Neg a
    Gt a b -> bin Gt a b
    Lt a b -> bin Lt a b
    Eq a b -> bin Eq a b
    GtE a b -> bin GtE a b
    LtE a b -> bin LtE a b
    NotEq a b -> bin NotEq a b
    And a b -> bin And a b
    Or a b -> bin Or a b
    IsNull a -> un IsNull a
    IsNotNull a -> un IsNotNull a
    CountOf a -> un CountOf a
    SumOf a -> un SumOf a
    AvgOf a -> un AvgOf a
    MinOf a -> un MinOf a
    MaxOf a -> un MaxOf a
    _ -> pure (Right e)
  where
    -- \| 递归处理两个子表达式
    bin ctor a b = do
        ra <- substSubqueries db a env
        case ra of
            Left err -> pure (Left err)
            Right a' -> do
                rb <- substSubqueries db b env
                pure (ctor a' <$> rb)
    -- \| 递归处理一个子表达式
    un ctor a = do
        ra <- substSubqueries db a env
        pure (ctor <$> ra)

-- | 跑子查询：翻译成算子树再求值，外层行做相关子查询的绑定
runSubqueryRows :: (MonadStorage m) => Database -> Subquery -> Row -> Execution m (Either String [Row])
runSubqueryRows db sq outer = case translate (subqueryStatement sq) of
    Left e -> pure (Left e)
    Right op -> case mapM bind (subqueryColumns sq) of
        Left err -> pure (Left err)
        Right bindings -> case bindOptimizedRelOp db (map fst (bindings ++ outer)) op of
            Left err -> pure (Left err)
            Right bound ->
                materialize
                    (show ("subquery", subqueryStatement sq, bindings, fallback))
                    (evalRelOpIn db (bindings ++ outer) bound)
  where
    -- \| 原始调用未证明依赖完整，保留整个外层行
    fallback = case sq of
        Subquery{} -> Just outer
        BoundSubquery{} -> Nothing
    -- \| 给外层物理列补回已解析的限定名
    bind (column, expression) = (,) column <$> bindingReferenceValue expression outer

-- | 单子求值：Scan/点查/范围查都问存储
evalRelOpM :: (MonadStorage m) => Database -> RelOp -> m (Either String [Row])
evalRelOpM = evalRelOpWithBudgetM defaultQueryMemoryBytes

-- | 查询结束或失败时丢弃整个独立工作区
evalRelOpWithBudgetM :: (MonadStorage m) => Int -> Database -> RelOp -> m (Either String [Row])
evalRelOpWithBudgetM budget db op = evalStateT (evalRelOpIn db [] op) (Workspace budget HM.empty)

-- | 纯求值（内存存储，子查询走同一条路径）
evalRelOp :: Database -> RelOp -> Either String [Row]
evalRelOp db op = do
    (result, _) <- runMemoryStorage (evalRelOpM db op) db
    result

-- | 带外层行的执行器
evalRelOpIn :: (MonadStorage m) => Database -> Row -> RelOp -> Execution m (Either String [Row])
evalRelOpIn db outer op = do
    result <- evalNode db outer op
    free <- gets remainingBytes
    pure (result >>= checkedRows free "operator result")

-- | 在当前查询的预算内执行一个算子
evalNode :: (MonadStorage m) => Database -> Row -> RelOp -> Execution m (Either String [Row])
evalNode _ _ Unit = pure (Right [[]])
evalNode db outer (Compute items op) = do
    rows <- evalRelOpIn db outer op
    case rows of
        Left e -> pure (Left e)
        Right rs
            | not (any (hasSubquery . snd) items) -> do
                free <- gets remainingBytes
                pure (rowsLimited free maxBound (fmap Just . computeRow outer items) rs)
            | otherwise -> do
                table <- bindingsTableM db outer (map snd items) rs
                free <- gets remainingBytes
                pure (table >>= \t -> rowsLimited free maxBound (fmap Just . computeBound t) rs)
  where
    refs = nub (concatMap (subquerySlotsIn . snd) items)
    -- \| 用这一行绑定换好的表达式算出一行
    computeBound table r = do
        es <- boundExprs refs (r ++ outer) table
        mapM (\(label, e) -> (,) label <$> evalExpr e (r ++ outer)) (zip (map fst items) es)
evalNode db outer (Aggregate keys aggs op) =
    evalNode db outer (BoundAggregate [(name, Col name) | name <- keys] aggs op)
-- | 缓存已计入预算，直接计数无需再复制带别名的行
evalNode db _ (BoundAggregate [] [(label, CountAll)] (Derived Materialized _ op)) = do
    cached <- cachedCte db op
    pure (fmap (\rows -> [[(label, VInt (length rows))]]) cached)
evalNode db outer (BoundAggregate keys aggs op) = do
    rows <- evalRelOpIn db outer op
    free <- gets remainingBytes
    pure (rows >>= evalAggregate free outer keys aggs)
evalNode db _ (Scan mAlias tbl cols) = do
    res <- scanTable db tbl cols
    pure (res >>= orderedRows (relOpCols db (Scan mAlias tbl cols)) . prefixRows mAlias . restoreNumbers db tbl)
evalNode db outer (Lookup mAlias tbl col k) = do
    res <- lift (lookupByColumn tbl col k)
    case res of
        Left e -> pure (Left e)
        Right NoIndex -> scanFiltered db outer mAlias tbl (lookupCondition mAlias col k)
        Right (IndexRows rows) -> pure (orderedRows (relOpCols db (Lookup mAlias tbl col k)) (prefixRows mAlias (restoreNumbers db tbl rows)))
evalNode db outer (Range mAlias tbl col lo hi) = do
    res <- lift (scanRange tbl col lo hi)
    case res of
        Left e -> pure (Left e)
        Right Nothing -> scanFiltered db outer mAlias tbl (rangeCondition mAlias col lo hi)
        Right (Just rows) -> pure (orderedRows (relOpCols db (Range mAlias tbl col lo hi)) (prefixRows mAlias (restoreNumbers db tbl rows)))
evalNode db outer (Filter e op) = do
    rows <- evalRelOpIn db outer op
    case rows of
        Left err -> pure (Left err)
        Right rs
            | not (hasSubquery e) -> pure (filterM (evalCondForRow e . (++ outer)) rs)
            | otherwise -> do
                table <- bindingsTableM db outer [e] rs
                pure (table >>= \t -> filterM (keepBound t) rs)
  where
    refs = nub (subquerySlotsIn e)
    -- \| 用这一行绑定换好的条件判定
    keepBound table r = do
        e' <- boundExpr refs (r ++ outer) table
        evalCondForRow e' (r ++ outer)
evalNode db outer (Project cols op) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (map (project cols)) rows)
evalNode db outer (Distinct op) = do
    rows <- evalRelOpIn db outer op
    pure (distinctRows <$> rows)
evalNode db outer (Sort spec op) = sorted db outer op Nothing (Left spec)
evalNode db outer (BoundSort spec op) = sorted db outer op Nothing (Right (spec, outer))
evalNode db outer (Limit n (BoundSort spec op)) = sorted db outer op (Just n) (Right (spec, outer))
evalNode db outer (Limit n (Sort spec op)) = sorted db outer op (Just n) (Left spec)
evalNode db outer (Limit n (Compute items op))
    | not (any (hasSubquery . snd) items) = do
        rows <- evalRelOpIn db outer op
        free <- gets remainingBytes
        pure (rows >>= rowsLimited free n (fmap Just . computeRow outer items))
evalNode db outer (Limit n (Filter expression op))
    | not (hasSubquery expression) = do
        rows <- evalRelOpIn db outer op
        free <- gets remainingBytes
        pure (rows >>= rowsLimited free n keep)
  where
    -- \| 逐行过滤，不构建截断范围外的匹配清单
    keep row = do
        matched <- evalCondForRow expression (row ++ outer)
        Right (if matched then Just row else Nothing)
evalNode db outer (Limit n op) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (take n) rows)
evalNode db outer (Derived mode mAlias op) = do
    rows <- case mode of
        Inline -> evalRelOpIn db outer op
        -- CTE 本体独立绑定，外层行和引用别名不参与缓存。
        Materialized -> cachedCte db op
        Automatic -> materialize (show ("derived", op, outer)) (evalRelOpIn db outer op)
    pure (fmap (prefixRows mAlias) rows)
evalNode db outer (SemiJoin kind left right l r query) = do
    rows <- evalRelOpIn db outer l
    case rows of
        Left err -> pure (Left err)
        Right [] -> pure (Right [])
        Right leftRows -> withInput leftRows $ do
            -- \| 独立 IN 沿用子查询身份，跨算子复用结果
            let key = case query of
                    Just statement -> show ("subquery", statement, [] :: Row, Nothing :: Maybe Row)
                    Nothing -> show ("derived", r, outer)
            rightRows <- materialize key (evalRelOpIn db outer r)
            pure (rightRows >>= semiRows kind left right outer leftRows)
evalNode db outer (Join kind l r c) = do
    lres <- evalRelOpIn db outer l
    case lres of
        Left e -> pure (Left e)
        Right ls -> withInput ls $ do
            let nested = do
                    rres <- evalRelOpIn db outer r
                    case rres of
                        Left e -> pure (Left e)
                        Right rs -> withInput rs $ do
                            result <- joinRowsIn db outer kind (relOpCols db r) c ls rs
                            free <- gets remainingBytes
                            pure (result >>= checkedRows free "join result")
            case (r, equiKeys (relOpCols db l) (relOpCols db r) c) of
                (Scan mAlias t _, Just ks) ->
                    -- | 确认无索引就让全部左行共用一次右表扫描
                    let probe _ [] acc = pure (Right (concat (reverse acc)))
                        probe used (row : rest) acc = do
                            result <- probeIndexJoin db outer kind mAlias t ks (relOpCols db r) c row
                            case result of
                                Left err -> pure (Left err)
                                Right Nothing -> nested
                                Right (Just rows) -> do
                                    free <- gets remainingBytes
                                    case chargeRows "index join" (free - used) rows of
                                        Left err -> pure (Left err)
                                        Right available -> probe (free - available) rest (rows : acc)
                     in probe 0 ls []
                _ -> nested

-- | CTE 引用共享同一个独立绑定的结果
cachedCte :: MonadStorage m => Database -> RelOp -> Execution m (Either String [Row])
cachedCte db op = materialize (show ("cte", op)) (evalRelOpIn db [] op)

-- | 在子树完成后按剩余预算建立排序键
sorted :: (MonadStorage m) => Database -> Row -> RelOp -> Maybe Int -> RowOrdering -> Execution m (Either String [Row])
sorted db outer op limit ordering = do
    rows <- evalRelOpIn db outer op
    free <- gets remainingBytes
    either (pure . Left) (lift . sortQueryRows free limit ordering) rows

-- | 扫描后按条件过滤（点查/范围查退化成扫描时用）
scanFiltered ::
    (MonadStorage m) =>
    Database ->
    Row ->
    Maybe String ->
    String ->
    Expr ->
    Execution m (Either String [Row])
scanFiltered db outer mAlias tbl cond = do
    res <- scanTable db tbl Nothing
    pure $ do
        rows <- res >>= orderedRows (relOpCols db (Scan mAlias tbl Nothing)) . prefixRows mAlias . restoreNumbers db tbl
        filterM (evalCondForRow cond . (++ outer)) rows

-- | 行数到阈值才值得并行分片
parallelRowThreshold :: Int
parallelRowThreshold = 1000

-- | 表够大且存储支持并行时按分片扫，否则顺序扫
scanTable :: (MonadStorage m) => Database -> String -> Maybe [String] -> Execution m (Either String [Row])
scanTable db tbl cols = do
    budget <- gets remainingBytes
    width <- lift parallelShards
    if width > 1 && rows >= parallelRowThreshold
        then lift (scanShardsWithin budget width tbl cols)
        else do
            result <- lift (maybe (scan tbl) (scanColumns tbl) cols)
            pure (result >>= checkedRows budget "scan")
  where
    -- \| 统计里的行数，没有统计算 0
    rows = maybe 0 metaRowCount (tableMetaOf db tbl)

-- | 按输出值去重并保留首次行序
distinctRows :: [Row] -> [Row]
distinctRows = go HS.empty
  where
    -- \| 只输出尚未遇到的值组合
    go _ [] = []
    go seen (row : rows)
        | HS.member key seen = go seen rows
        | otherwise = row : go (HS.insert key seen) rows
      where
        key = map (canonicalValue . snd) row

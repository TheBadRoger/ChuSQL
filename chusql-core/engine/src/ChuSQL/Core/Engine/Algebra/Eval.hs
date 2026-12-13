{-# LANGUAGE TupleSections #-}

module ChuSQL.Core.Engine.Algebra.Eval (evalRelOp, evalRelOpM, evalExprM, evalCondForRowM) where

import ChuSQL.Core.Engine.Algebra.Cost (tableMetaOf)
import ChuSQL.Core.Engine.Algebra.Expr (evalCondForRow, evalExpr, hasSubquery, quantifiedCompare, subqueryColumns, subquerySlotsIn)
import ChuSQL.Core.Engine.Algebra.Op
import ChuSQL.Core.Engine.Algebra.Planner (translate)
import ChuSQL.Core.Engine.Algebra.Sort (sortBoundRows, sortRows, sortRowsTopK)
import ChuSQL.Core.Engine.Builtin (aggregateArg, builtinOfExpr, inValues, invokeBuiltin, unsupportedAggregate)
import ChuSQL.Core.Engine.Runtime.Relation (bindOptimizedRelOp, orderRow)
import ChuSQL.Core.Engine.Storage (IndexResult (..), MonadStorage (..))
import ChuSQL.Core.Engine.Storage.Memory (runMemoryStorage)
import ChuSQL.Core.Engine.Syntax.AST (Expr (..), JoinKind (..), Subquery (..))
import ChuSQL.Core.Model
import Control.Monad (filterM, foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, gets, modify')
import Data.Bifunctor (first)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.List (nub)

-- 执行：按算子树算出结果行，外层行供相关子查询引用。

-- | 单次执行共享已物化结果，不跨查询保留
type Execution m a = StateT (HM.HashMap String [Row]) m a

-- | 首次使用时执行，成功结果供后续引用复用
materialize :: (Monad m) => String -> Execution m (Either String [Row]) -> Execution m (Either String [Row])
materialize key action = do
    cached <- gets (HM.lookup key)
    case cached of
        Just rows -> pure (Right rows)
        Nothing -> do
            result <- action
            case result of
                Left _ -> pure result
                Right rows -> do
                    modify' (HM.insert key rows)
                    pure result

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
filterPairsM db outer kind ncols cond lrows rrows = go lrows [] HM.empty
  where
    refs = subquerySlotsIn cond
    -- \| 逐左行配对，左连接没配上就补 NULL
    go [] acc _ = pure (Right (reverse acc))
    go (l : ls) acc cache = do
        hits <- keep l rrows [] cache
        case hits of
            Left e -> pure (Left e)
            Right (hs, nextCache) -> do
                let hs' = case (kind, hs) of
                        (LeftJoin, []) -> [l ++ nullRow]
                        _ -> hs
                go ls (reverse hs' ++ acc) nextCache
    -- \| 拿一行右行去比条件
    keep _ [] acc cache = pure (Right (reverse acc, cache))
    keep l (r : rs) acc cache = do
        let env = l ++ r ++ outer
        case bindingKey refs env of
            Left err -> pure (Left err)
            Right key -> do
                resolved <- case HM.lookup key cache of
                    Just expression -> pure (Right expression)
                    Nothing -> substSubqueries db cond env
                case resolved of
                    Left e -> pure (Left e)
                    Right expression -> case evalCondForRow expression env of
                        Left e -> pure (Left e)
                        Right matches -> keep l rs (if matches then (l ++ r) : acc else acc) (HM.insert key expression cache)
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
                    case orderedRows rcols (prefixRows mAlias rows) of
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

-- | 按分组键把行分组，保留分组首次出现的顺序
groupRows :: Row -> [Expr] -> [Row] -> Either String [([Value], [Row])]
groupRows outer keys rows = go rows (HM.empty, [])
  where
    -- \| 逐行塞进对应分组，并记住分组首次出现的顺序
    go [] (acc, order) = Right [(k, reverse (HM.lookupDefault [] k acc)) | k <- reverse order]
    go (r : rs) (acc, order) = do
        k <- groupKey outer keys r
        let order' = if HM.member k acc then order else k : order
        go rs (HM.insertWith (++) k [r] acc, order')

-- | 一组行上求同一个表达式（外层列从 outer 取）
valuesOf :: Row -> Expr -> [Row] -> Either String [Value]
valuesOf outer e = mapM (evalExpr e . (++ outer))

-- | 一个聚合算子在一组行上的结果，统一走内置函数权威
evalAgg :: Row -> Expr -> [Row] -> Either String Value
evalAgg outer agg rows = case builtinOfExpr agg of
    Nothing -> Left unsupportedAggregate
    Just builtin -> do
        vs <- maybe (Right []) (\e -> valuesOf outer e rows) (aggregateArg agg)
        invokeBuiltin builtin (length rows) vs

-- | 一组的输出行：分组列 + 各聚合值
oneGroup :: Row -> [String] -> [(String, Expr)] -> ([Value], [Row]) -> Either String Row
oneGroup outer keys aggs (keyValues, rows) = do
    values <- mapM (\(_, e) -> evalAgg outer e rows) aggs
    Right (zip keys keyValues ++ zip (map fst aggs) values)

-- | 分组求值：没有分组列时，即使没有行也要出一行
evalAggregate :: Row -> [(String, Expr)] -> [(String, Expr)] -> [Row] -> Either String [Row]
evalAggregate outer keys aggs rows = do
    groups <- groupRows outer (map snd keys) rows
    let top = if null keys && null groups then [([], [])] else groups
    mapM (oneGroup outer (map fst keys) aggs) top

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
bindingSamples :: [Expr] -> Row -> [Row] -> Either String [(String, Row)]
bindingSamples refs outer rows = go rows HM.empty []
  where
    -- \| 逐行按绑定键去重
    go [] _ acc = Right (reverse acc)
    go (r : rs) seen acc = do
        let env = r ++ outer
        k <- bindingKey refs env
        case HM.lookup k seen of
            Just _ -> go rs seen acc
            Nothing -> go rs (HM.insert k () seen) ((k, env) : acc)

-- | 每个绑定只换一次子查询，得到绑定到表达式的表
bindingsTableM ::
    (MonadStorage m) =>
    Database ->
    Row ->
    [Expr] ->
    [Row] ->
    Execution m (Either String (HM.HashMap String [Expr]))
bindingsTableM db outer exprs rows = case bindingSamples refs outer rows of
    Left err -> pure (Left err)
    Right samples -> do
        built <- mapM swap samples
        pure (fmap HM.fromList (sequence built))
  where
    refs = nub (concatMap subquerySlotsIn exprs)
    -- \| 一个绑定样本上把子查询全换成字面量
    swap (key, env) = do
        es <- mapM (\e -> substSubqueries db e env) exprs
        pure (fmap (key,) (sequence es))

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
rowsLimited :: Int -> (Row -> Either String (Maybe Row)) -> [Row] -> Either String [Row]
rowsLimited limit transform rows = reverse . snd <$> foldM step (max 0 limit, []) rows
  where
    -- \| 截断后继续检查错误，避免隐藏后续求值失败
    step (remaining, kept) row = do
        result <- transform row
        Right $ case result of
            Just computed | remaining > 0 -> (remaining - 1, computed : kept)
            _ -> (remaining, kept)

-- | 表达式求值（先把子查询求成字面量）
evalExprM :: (MonadStorage m) => Database -> Expr -> Row -> m (Either String Value)
evalExprM db e env = evalStateT (evalExprIn db e env) HM.empty

-- | 在当前执行中求值并共享子查询物化
evalExprIn :: (MonadStorage m) => Database -> Expr -> Row -> Execution m (Either String Value)
evalExprIn db e env = do
    e' <- substSubqueries db e env
    pure (e' >>= \x -> evalExpr x env)

-- | 条件求值（先把子查询求成字面量）
evalCondForRowM :: (MonadStorage m) => Database -> Expr -> Row -> m (Either String Bool)
evalCondForRowM db e env = evalStateT (evalCondIn db e env) HM.empty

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
evalRelOpM db op = evalStateT (evalRelOpIn db [] op) HM.empty

-- | 纯求值（内存存储，子查询走同一条路径）
evalRelOp :: Database -> RelOp -> Either String [Row]
evalRelOp db op = do
    (result, _) <- runMemoryStorage (evalRelOpM db op) db
    result

-- | 带外层行的执行器
evalRelOpIn :: (MonadStorage m) => Database -> Row -> RelOp -> Execution m (Either String [Row])
evalRelOpIn _ _ Unit = pure (Right [[]])
evalRelOpIn db outer (Compute items op) = do
    rows <- evalRelOpIn db outer op
    case rows of
        Left e -> pure (Left e)
        Right rs
            | not (any (hasSubquery . snd) items) -> pure (mapM (computeRow outer items) rs)
            | otherwise -> do
                table <- bindingsTableM db outer (map snd items) rs
                pure (table >>= \t -> traverse (computeBound t) rs)
  where
    refs = nub (concatMap (subquerySlotsIn . snd) items)
    -- \| 用这一行绑定换好的表达式算出一行
    computeBound table r = do
        es <- boundExprs refs (r ++ outer) table
        mapM (\(label, e) -> (,) label <$> evalExpr e (r ++ outer)) (zip (map fst items) es)
evalRelOpIn db outer (Aggregate keys aggs op) = do
    rows <- evalRelOpIn db outer op
    pure (rows >>= evalAggregate outer [(name, Col name) | name <- keys] aggs)
evalRelOpIn db outer (BoundAggregate keys aggs op) = do
    rows <- evalRelOpIn db outer op
    pure (rows >>= evalAggregate outer keys aggs)
evalRelOpIn db _ (Scan mAlias tbl cols) = do
    res <- scanTable db tbl cols
    pure (res >>= orderedRows (relOpCols db (Scan mAlias tbl cols)) . prefixRows mAlias)
evalRelOpIn db outer (Lookup mAlias tbl col k) = do
    res <- lift (lookupByColumn tbl col k)
    case res of
        Left e -> pure (Left e)
        Right NoIndex -> scanFiltered db outer mAlias tbl (lookupCondition mAlias col k)
        Right (IndexRows rows) -> pure (orderedRows (relOpCols db (Lookup mAlias tbl col k)) (prefixRows mAlias rows))
evalRelOpIn db outer (Range mAlias tbl col lo hi) = do
    res <- lift (scanRange tbl col lo hi)
    case res of
        Left e -> pure (Left e)
        Right Nothing -> scanFiltered db outer mAlias tbl (rangeCondition mAlias col lo hi)
        Right (Just rows) -> pure (orderedRows (relOpCols db (Range mAlias tbl col lo hi)) (prefixRows mAlias rows))
evalRelOpIn db outer (Filter e op) = do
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
evalRelOpIn db outer (Project cols op) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (map (project cols)) rows)
evalRelOpIn db outer (Distinct op) = do
    rows <- evalRelOpIn db outer op
    pure (distinctRows <$> rows)
evalRelOpIn db outer (Sort spec op) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (sortRows spec) rows)
evalRelOpIn db outer (BoundSort spec op) = do
    rows <- evalRelOpIn db outer op
    pure (rows >>= sortBoundRows spec outer)
evalRelOpIn db outer (Limit n (Compute items op))
    | not (any (hasSubquery . snd) items) = do
        rows <- evalRelOpIn db outer op
        pure (rows >>= rowsLimited n (fmap Just . computeRow outer items))
evalRelOpIn db outer (Limit n (Filter expression op))
    | not (hasSubquery expression) = do
        rows <- evalRelOpIn db outer op
        pure (rows >>= rowsLimited n keep)
  where
    -- \| 逐行过滤，不构建截断范围外的匹配清单
    keep row = do
        matched <- evalCondForRow expression (row ++ outer)
        Right (if matched then Just row else Nothing)
evalRelOpIn db outer (Limit n (Sort spec op)) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (sortRowsTopK spec n) rows)
evalRelOpIn db outer (Limit n op) = do
    rows <- evalRelOpIn db outer op
    pure (fmap (take n) rows)
evalRelOpIn db outer (Derived mAlias op) = do
    rows <- materialize (show ("derived", op, outer)) (evalRelOpIn db outer op)
    pure (fmap (prefixRows mAlias) rows)
evalRelOpIn db outer (SemiJoin kind left right l r query) = do
    rows <- evalRelOpIn db outer l
    case rows of
        Left err -> pure (Left err)
        Right [] -> pure (Right [])
        Right leftRows -> do
            -- \| 独立 IN 沿用子查询身份，跨算子复用结果
            let key = case query of
                    Just statement -> show ("subquery", statement, [] :: Row, Nothing :: Maybe Row)
                    Nothing -> show ("derived", r, outer)
            rightRows <- materialize key (evalRelOpIn db outer r)
            pure (rightRows >>= semiRows kind left right outer leftRows)
evalRelOpIn db outer (Join kind l r c) = do
    lres <- evalRelOpIn db outer l
    case lres of
        Left e -> pure (Left e)
        Right ls -> do
            let nested = do
                    rres <- evalRelOpIn db outer r
                    case rres of
                        Left e -> pure (Left e)
                        Right rs -> joinRowsIn db outer kind (relOpCols db r) c ls rs
            case (r, equiKeys (relOpCols db l) (relOpCols db r) c) of
                (Scan mAlias t _, Just ks) ->
                    -- | 确认无索引就让全部左行共用一次右表扫描
                    let probe [] acc = pure (Right (concat (reverse acc)))
                        probe (row : rest) acc = do
                            result <- probeIndexJoin db outer kind mAlias t ks (relOpCols db r) c row
                            case result of
                                Left err -> pure (Left err)
                                Right Nothing -> nested
                                Right (Just rows) -> probe rest (rows : acc)
                     in probe ls []
                _ -> nested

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
        rows <- res >>= orderedRows (relOpCols db (Scan mAlias tbl Nothing)) . prefixRows mAlias
        filterM (evalCondForRow cond . (++ outer)) rows

-- | 行数到阈值才值得并行分片
parallelRowThreshold :: Int
parallelRowThreshold = 1000

-- | 表够大且存储支持并行时按分片扫，否则顺序扫
scanTable :: (MonadStorage m) => Database -> String -> Maybe [String] -> Execution m (Either String [Row])
scanTable db tbl cols = do
    width <- lift parallelShards
    if width > 1 && rows >= parallelRowThreshold
        then lift (scanShards width tbl cols)
        else lift (maybe (scan tbl) (scanColumns tbl) cols)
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

module ChuSQL.Core.Engine.Builtin (
    Builtin (..),
    builtinNames,
    resolveBuiltin,
    builtinName,
    invokeBuiltin,
    invokeBuiltinOn,
    builtinOfExpr,
    builtinNode,
    aggregateArg,
    unsupportedAggregate,
    Operator (..),
    operatorOfExpr,
    operatorSymbol,
    operatorOfCompare,
    compareNode,
    executeOperator,
    threeValuedNot,
    inValues,
) where

import ChuSQL.Core.Engine.Syntax.AST (CompareOp (..), Expr (..))
import ChuSQL.Core.Model (ColumnType (..), Value (..), compareValue, decimalNumber, hasTypeCapability)
import ChuSQL.Core.Runtime (TypeCapability (..), builtinTypes, validateValue)
import Data.Char (toLower)
import Data.Scientific (Scientific, base10Exponent, coefficient, normalize, scientific)

-- 内置函数与运算符的唯一权威：名称解析和求值都只在这里实现一次。

-- | 内置聚合函数
data Builtin = BCountAll | BCount | BSum | BAvg | BMin | BMax
    deriving (Show, Eq, Enum, Bounded)

-- | 名字到内置函数的对照表，解析只认这张表
builtinNames :: [(String, Builtin)]
builtinNames =
    [ ("count", BCount)
    , ("sum", BSum)
    , ("avg", BAvg)
    , ("min", BMin)
    , ("max", BMax)
    ]

-- | 按名字解析内置函数，名字不分大小写
resolveBuiltin :: String -> Maybe Builtin
resolveBuiltin name = lookup (map toLower name) builtinNames

-- | 内置函数在 SQL 里的名字
builtinName :: Builtin -> String
builtinName BCountAll = "count"
builtinName b = case [n | (n, x) <- builtinNames, x == b] of
    (n : _) -> n
    [] -> "count"

-- | 在一组上调用内置函数：给出行数与各行的参数值
invokeBuiltin :: Builtin -> Int -> [Value] -> Either String Value
invokeBuiltin builtin rows = invokeBuiltinOn builtin rows Right

-- | 逐行聚合，保留参数错误优先于累加错误的顺序
invokeBuiltinOn :: Builtin -> Int -> (a -> Either String Value) -> [a] -> Either String Value
invokeBuiltinOn BCountAll rows _ _ = Right (VInt rows)
invokeBuiltinOn builtin _ evaluate rows = go 0 (Right VNull) rows
  where
    -- | 只保留非空计数和当前值
    go count total [] = case builtin of
        BCount -> Right (VInt count)
        BAvg | count > 0 -> do
            value <- total
            case value of
                VDecimal n -> decimalDivide n (fromIntegral count)
                _ -> do
                    n <- numberOf value
                    Right (VFloat (n / fromIntegral count))
        _ -> total
    go count total (row : rest) = do
        value <- evaluate row
        if value == VNull
            then go count total rest
            else do
                let next = total >>= accumulate value
                    size = count + 1
                size `seq` forceNumber next `seq` go size next rest
    -- | 数值字段立即求值，避免保留整条累加链
    forceNumber (Right (VInt n)) = n `seq` ()
    forceNumber (Right (VDecimal n)) = coefficient n `seq` ()
    forceNumber (Right (VFloat n)) = n `seq` ()
    forceNumber _ = ()
    -- | 各聚合沿用原始输入顺序和数值规则
    accumulate value previous = case builtin of
        BCount -> Right VNull
        BMin -> Right (if previous == VNull then value else lower previous value)
        BMax -> Right (if previous == VNull then value else higher previous value)
        _ -> evalArith OpAdd (if previous == VNull then VInt 0 else previous) value

-- | 聚合节点对应的内置函数；其余节点给 Nothing
builtinOfExpr :: Expr -> Maybe Builtin
builtinOfExpr CountAll = Just BCountAll
builtinOfExpr (CountOf _) = Just BCount
builtinOfExpr (SumOf _) = Just BSum
builtinOfExpr (AvgOf _) = Just BAvg
builtinOfExpr (MinOf _) = Just BMin
builtinOfExpr (MaxOf _) = Just BMax
builtinOfExpr _ = Nothing

-- | 内置函数对应的 AST 节点
builtinNode :: Builtin -> Expr -> Expr
builtinNode BCountAll _ = CountAll
builtinNode BCount e = CountOf e
builtinNode BSum e = SumOf e
builtinNode BAvg e = AvgOf e
builtinNode BMin e = MinOf e
builtinNode BMax e = MaxOf e

-- | 聚合调用的参数表达式，COUNT(*) 没有参数
aggregateArg :: Expr -> Maybe Expr
aggregateArg (CountOf x) = Just x
aggregateArg (SumOf x) = Just x
aggregateArg (AvgOf x) = Just x
aggregateArg (MinOf x) = Just x
aggregateArg (MaxOf x) = Just x
aggregateArg _ = Nothing

-- | 只支持这几个聚合函数
unsupportedAggregate :: String
unsupportedAggregate = "only COUNT, SUM, AVG, MIN and MAX can be aggregated"

-- | 能当数用的值
numberOf :: Value -> Either String Double
numberOf (VInt n) = Right (fromIntegral n)
numberOf (VFloat d) = Right d
numberOf _ = Left "type error: expected a number"

-- | 取更小的那个
lower :: Value -> Value -> Value
lower a b = if compareValue b a == LT then b else a

-- | 取更大的那个
higher :: Value -> Value -> Value
higher a b = if compareValue b a == GT then b else a

-- | 运算符：AST 里的每个运算节点对应一个
data Operator
    = OpAdd
    | OpSub
    | OpMul
    | OpDiv
    | OpNeg
    | OpGt
    | OpLt
    | OpEq
    | OpGtE
    | OpLtE
    | OpNe
    | OpAnd
    | OpOr
    deriving (Show, Eq, Enum, Bounded)

-- | 运算符的 SQL 写法
operatorSymbol :: Operator -> String
operatorSymbol OpAdd = "+"
operatorSymbol OpSub = "-"
operatorSymbol OpMul = "*"
operatorSymbol OpDiv = "/"
operatorSymbol OpNeg = "-"
operatorSymbol OpGt = ">"
operatorSymbol OpLt = "<"
operatorSymbol OpEq = "="
operatorSymbol OpGtE = ">="
operatorSymbol OpLtE = "<="
operatorSymbol OpNe = "<>"
operatorSymbol OpAnd = "AND"
operatorSymbol OpOr = "OR"

-- | 运算节点对应的运算符；其余节点给 Nothing
operatorOfExpr :: Expr -> Maybe Operator
operatorOfExpr (Add _ _) = Just OpAdd
operatorOfExpr (Sub _ _) = Just OpSub
operatorOfExpr (Mul _ _) = Just OpMul
operatorOfExpr (Div _ _) = Just OpDiv
operatorOfExpr (Neg _) = Just OpNeg
operatorOfExpr (Gt _ _) = Just OpGt
operatorOfExpr (Lt _ _) = Just OpLt
operatorOfExpr (Eq _ _) = Just OpEq
operatorOfExpr (GtE _ _) = Just OpGtE
operatorOfExpr (LtE _ _) = Just OpLtE
operatorOfExpr (NotEq _ _) = Just OpNe
operatorOfExpr (And _ _) = Just OpAnd
operatorOfExpr (Or _ _) = Just OpOr
operatorOfExpr _ = Nothing

-- | 量词比较里的比较运算符
operatorOfCompare :: CompareOp -> Operator
operatorOfCompare CmpEq = OpEq
operatorOfCompare CmpNe = OpNe
operatorOfCompare CmpGt = OpGt
operatorOfCompare CmpGtE = OpGtE
operatorOfCompare CmpLt = OpLt
operatorOfCompare CmpLtE = OpLtE

-- | 量词比较在字面量上的节点
compareNode :: CompareOp -> Expr -> Expr -> Expr
compareNode CmpEq = Eq
compareNode CmpNe = NotEq
compareNode CmpGt = Gt
compareNode CmpGtE = GtE
compareNode CmpLt = Lt
compareNode CmpLtE = LtE

-- | 运算符求值：算错个数是内部错误
executeOperator :: Operator -> [Value] -> Either String Value
executeOperator op vs = case (op, vs) of
    (OpNeg, [x]) -> evalNeg x
    (OpGt, [x, y]) -> compareValues OrdCapability (== GT) x y
    (OpLt, [x, y]) -> compareValues OrdCapability (< EQ) x y
    (OpEq, [x, y]) -> compareValues EqCapability (== EQ) x y
    (OpGtE, [x, y]) -> compareValues OrdCapability (>= EQ) x y
    (OpLtE, [x, y]) -> compareValues OrdCapability (<= EQ) x y
    (OpNe, [x, y]) -> compareValues EqCapability (/= EQ) x y
    (OpAnd, [x, y]) -> andValues x y
    (OpOr, [x, y]) -> orValues x y
    (_, [x, y]) | op `elem` [OpAdd, OpSub, OpMul, OpDiv] -> evalArith op x y
    _ -> Left ("internal error: wrong operand count for operator " ++ operatorSymbol op)

-- | 取负
evalNeg :: Value -> Either String Value
evalNeg VNull = Right VNull
evalNeg (VInt n) = checkedInteger (negate (toInteger n))
evalNeg (VDecimal d) = Right (VDecimal (negate d))
evalNeg (VFloat d) = Right (VFloat (negate d))
evalNeg _ = Left "type error: expected a number"

-- | 机器整数运算禁止回绕
checkedInteger :: Integer -> Either String Value
checkedInteger n
    | n < toInteger (minBound :: Int) || n > toInteger (maxBound :: Int) = Left "integer arithmetic overflow"
    | otherwise = Right (VInt (fromInteger n))

-- | 十进制除法与平均值统一在第 308 位取偶
decimalDivide :: Scientific -> Scientific -> Either String Value
decimalDivide _ 0 = Left "division by zero"
decimalDivide x y = decimalResult (scientific scaled (-308))
  where
    scaled = round (toRational x * 10 ^ (308 :: Int) / toRational y)

-- | 限制中间结果的整数位和小数位
decimalResult :: Scientific -> Either String Value
decimalResult n
    | base10Exponent n < -308 = decimalDivide n 1
    | abs n >= 10 ^ (308 :: Int) = Left "decimal value exceeds precision"
    | otherwise = Right (VDecimal (normalize n))

-- | 不经浮点数计算整数和十进制表达式
evalArith :: Operator -> Value -> Value -> Either String Value
evalArith _ VNull _ = Right VNull
evalArith _ _ VNull = Right VNull
evalArith OpDiv (VInt x) (VInt y)
    | y == 0 = Left "division by zero"
    | x == minBound && y == -1 = Left "integer division overflow"
    | otherwise = Right (VInt (x `quot` y))
evalArith op (VInt x) (VInt y) = checkedInteger (combine op (toInteger x) (toInteger y))
evalArith op x y
    | Just a <- decimalNumber x, Just b <- decimalNumber y =
        if floating x || floating y
            then case (realToFrac a, realToFrac b) of
                (_, 0) | op == OpDiv -> Left "division by zero"
                (p, q) -> Right (VFloat (if op == OpDiv then p / q else combine op p q))
            else if op == OpDiv then decimalDivide a b else decimalResult (combine op a b)
    | otherwise = Left "type error: expected two numbers"
  where
    -- | 混合运算中显式浮点数优先
    floating VFloat{} = True
    floating _ = False

-- | 三种表示共用加减乘规则
combine :: Num n => Operator -> n -> n -> n
combine OpAdd = (+)
combine OpSub = (-)
combine _ = (*)

-- | 比较两个值：NULL 给 NULL，其余按全序比
compareValues :: TypeCapability -> (Ordering -> Bool) -> Value -> Value -> Either String Value
compareValues capability rel x y
    | x == VNull || y == VNull = Right VNull
    | comparableValue capability x y = Right (VBool (rel (compareValue x y)))
    | otherwise = Left "type error: cannot compare these values"

-- | 两个值是否落在可以用全序比较的同一族里
comparableValue :: TypeCapability -> Value -> Value -> Bool
comparableValue _ VDecimal{} y = case decimalNumber y of
    Just _ -> True
    Nothing -> False
comparableValue _ x VDecimal{} = case decimalNumber x of
    Just _ -> True
    Nothing -> False
comparableValue _ (VInt _) (VFloat _) = True
comparableValue _ (VFloat _) (VInt _) = True
comparableValue _ (VInt _) (VInt _) = True
comparableValue _ (VFloat _) (VFloat _) = True
comparableValue _ (VStr _) (VStr _) = True
comparableValue _ (VBool _) (VBool _) = True
comparableValue _ (VEnum left xs _) (VEnum right ys _) = left == right && xs == ys
comparableValue capability (VRuntime left x) (VRuntime right y) =
    left == right
        && hasTypeCapability capability (CRuntime left)
        && validateValue builtinTypes left x == Right ()
        && validateValue builtinTypes right y == Right ()
comparableValue _ _ _ = False

-- | 逻辑与的三值真值表
andValues :: Value -> Value -> Either String Value
andValues (VBool False) _ = Right (VBool False)
andValues _ (VBool False) = Right (VBool False)
andValues (VBool True) (VBool True) = Right (VBool True)
andValues VNull (VBool True) = Right VNull
andValues (VBool True) VNull = Right VNull
andValues VNull VNull = Right VNull
andValues _ _ = Left "type error: expected two booleans"

-- | 逻辑或的三值真值表
orValues :: Value -> Value -> Either String Value
orValues (VBool True) _ = Right (VBool True)
orValues _ (VBool True) = Right (VBool True)
orValues (VBool False) (VBool False) = Right (VBool False)
orValues VNull (VBool False) = Right VNull
orValues (VBool False) VNull = Right VNull
orValues VNull VNull = Right VNull
orValues _ _ = Left "type error: expected two booleans"

-- | NOT 的三值取反
threeValuedNot :: Value -> Value
threeValuedNot (VBool b) = VBool (not b)
threeValuedNot _ = VNull

-- | IN 空集为假，非空集按三值逻辑比较
inValues :: Value -> [Value] -> Either String Value
inValues _ [] = Right (VBool False)
inValues VNull _ = Right VNull
inValues v vs = do
    results <- mapM (\x -> executeOperator OpEq [v, x]) vs
    Right $
        if VBool True `elem` results
            then VBool True
            else if VNull `elem` results then VNull else VBool False

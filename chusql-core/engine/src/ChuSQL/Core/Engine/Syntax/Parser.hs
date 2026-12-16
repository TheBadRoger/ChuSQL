{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE LambdaCase #-}

module ChuSQL.Core.Engine.Syntax.Parser (parseStatement, parseExpression) where

import ChuSQL.Core.Engine.Algebra.Expr (hasAggregate, hasSubquery)
import ChuSQL.Core.Engine.Builtin (Builtin (..), builtinName, builtinNames, builtinNode, compareNode)
import ChuSQL.Core.Engine.Runtime.Dependencies (queryTables)
import ChuSQL.Core.Engine.Runtime.Types
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Model (Column (..), ColumnType (..), ScalarType (..), Value (..), parseColumnType, parseNumber, plainColumn, scalarTypes, validEnumLabels)
import Control.Monad (foldM, unless, void, when)
import Data.Either (partitionEithers)
import Control.Monad.Combinators.Expr (Operator (..), makeExprParser)
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit, isSpace, toLower, toUpper)
import Data.Functor (($>))
import Data.List (intercalate, isInfixOf)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as Lxr

-- SQL 解析：词法 + 语法，把文本变成语句树。

type Parser = Parsec Void String

-- | 跳过空白
sc :: Parser ()
sc = Lxr.space space1 (Lxr.skipLineComment "--") (Lxr.skipBlockComment "/*" "*/")

-- | 词后面吃掉空白
lexeme :: Parser a -> Parser a
lexeme = Lxr.lexeme sc

-- | 读一个符号
symbol :: String -> Parser String
symbol = Lxr.symbol sc

-- | 读关键字（不分大小写）
keyword :: String -> Parser ()
keyword k = lexeme $ try $ do
    _ <- string' k
    notFollowedBy (satisfy isIdentChar)

-- | 读一个名字
identifier :: Parser String
identifier = lexeme $ do
    first <- satisfy (\ch -> isAlpha ch || ch == '_')
    rest <- many (satisfy isIdentChar)
    return (first : rest)

-- | 账号名：裸名字或单引号字符串
userName :: Parser String
userName = identifier <|> stringLit

-- | 名字里允许的字符
isIdentChar :: Char -> Bool
isIdentChar ch = isAlphaNum ch || ch == '_'

-- | 读一个整数
integer :: Parser Int
integer = lexeme $ do
    n <- Lxr.decimal
    if n > toInteger (maxBound :: Int) then fail "integer out of range" else pure (fromInteger n)

-- | 精确读取数字，超出机器整数的字面量走十进制
numericLiteral :: Parser Value
numericLiteral = lexeme $ do
    (text, _) <- match Lxr.scientific
    number <- either fail pure (parseNumber text)
    pure $ case toBoundedInteger number of
        Just n | all isDigit text -> VInt n
        _ -> VDecimal number

-- | 保留整数除法和小数字面量的区别
numericExpr :: Parser Expr
numericExpr = numericLiteral >>= \case
    VInt n -> pure (LitInt n)
    VDecimal n -> pure (LitDecimal n)
    _ -> fail "expected a number"

-- | 解析显式类型转换
castExpr :: Parser Expr
castExpr = do
    keyword "cast"
    between (symbol "(") (symbol ")") $ do
        input <- expr
        target <- keyword "as" *> columnTypeP
        pure (Cast target input)

-- | 读一个字符串字面量
stringLit :: Parser String
stringLit = lexeme $ do
    _ <- char '\''
    s <- many stringChar
    _ <- char '\''
    return s

-- | 字符串里的一个字符
stringChar :: Parser Char
stringChar =
    choice
        [ '\'' <$ try (string "''")
        , satisfy (/= '\'')
        ]

-- | X'ABCD' 形式的二进制字面量，统一存成大写十六进制文本
blobLit :: Parser String
blobLit = lexeme $ do
    _ <- char 'x' <|> char 'X'
    _ <- char '\''
    s <- many (satisfy isHexDigit)
    _ <- char '\''
    return (map toUpper s)

-- | 升序或降序
sortDir :: Parser SortDir
sortDir = (Desc <$ keyword "desc") <|> (Asc <$ keyword "asc") <|> pure Asc

-- | LIMIT 后面的整数
limitClause :: Parser Int
limitClause = do
    keyword "limit"
    integer

-- | 能带表名的列名
qualifiedName :: Parser String
qualifiedName = do
    first <- identifier
    rest <- many (symbol "." *> identifier)
    return (intercalate "." (first : rest))

-- | 读一个表达式
expr :: Parser Expr
expr = makeExprParser atom operatorTable

-- | 运算符优先级（从紧到松）
operatorTable :: [[Operator Parser Expr]]
operatorTable =
    [ [Prefix (Neg <$ symbol "-")]
    , [InfixL (Mul <$ symbol "*"), InfixL (Div <$ symbol "/")]
    , [InfixL (Add <$ symbol "+"), InfixL (Sub <$ symbol "-")]
    , [InfixN comparisonOp]
    ,
        [ Postfix inPredicate
        , Postfix (try quantifiedCmp)
        , Postfix (IsNotNull <$ try (keyword "is" *> keyword "not" *> keyword "null"))
        , Postfix (IsNull <$ (keyword "is" *> keyword "null"))
        ]
    , [InfixL (And <$ keyword "AND")]
    , [InfixL (Or <$ keyword "OR")]
    ]

-- | 普通比较：读最长的运算符，后面不能是 ANY / ALL
comparisonOp :: Parser (Expr -> Expr -> Expr)
comparisonOp = try $ do
    op <- cmpOp
    notFollowedBy quantifierKeyword
    return (compareNode op)

-- | 量词：ANY 或 ALL
quantifierKeyword :: Parser Quantifier
quantifierKeyword = (AnyQ <$ keyword "any") <|> (AllQ <$ keyword "all")

-- | 比较运算符符号
cmpOp :: Parser CompareOp
cmpOp =
    choice
        [ CmpNe <$ try (symbol "<>" <|> symbol "!=")
        , CmpGtE <$ try (symbol ">=")
        , CmpLtE <$ try (symbol "<=")
        , CmpGt <$ symbol ">"
        , CmpLt <$ symbol "<"
        , CmpEq <$ symbol "="
        ]

-- | 量词比较 ANY / ALL
quantifiedCmp :: Parser (Expr -> Expr)
quantifiedCmp = do
    op <- cmpOp
    q <- quantifierKeyword
    sq <- between (symbol "(") (symbol ")") subquerySelect
    return (\e -> QuantCmp op e sq q)

-- | 最小的表达式单位
atom :: Parser Expr
atom =
    choice
        [ LitNull <$ keyword "null"
        , LitBool True <$ keyword "TRUE"
        , LitBool False <$ keyword "FALSE"
        , try (LitDate <$> (keyword "date" *> stringLit))
        , try (LitTimestamp <$> (keyword "timestamp" *> stringLit))
        , try (do kind <- choice [keyword name $> kind | (name, kind) <- scalarTypes]; TypedLiteral (CScalar kind) <$> stringLit)
        , try (LitBlob <$> blobLit)
        , numericExpr
        , try castExpr
        , LitStr <$> stringLit
        , try aggregateCall
        , try constructorCall
        , try scalarFunctionCall
        , try existsPredicate
        , Col <$> qualifiedName
        , try scalarSubquery
        , between (symbol "(") (symbol ")") expr
        ]

-- | [NOT] EXISTS (SELECT ...)
existsPredicate :: Parser Expr
existsPredicate = do
    negated <- (True <$ try (keyword "not" *> keyword "exists")) <|> (False <$ keyword "exists")
    sq <- between (symbol "(") (symbol ")") subquerySelect
    return (ExistsSub sq negated)

-- | 标量子查询：(SELECT ...)
scalarSubquery :: Parser Expr
scalarSubquery = ScalarSub <$> between (symbol "(") (symbol ")") subquerySelect

-- | 读 [NOT] IN：子查询或值清单
inPredicate :: Parser (Expr -> Expr)
inPredicate = do
    negated <- (True <$ try (keyword "not" *> keyword "in")) <|> (False <$ keyword "in")
    body <-
        between (symbol "(") (symbol ")") $
            choice
                [ Left <$> try subquerySelect
                , Right <$> sepBy1 expr (symbol ",")
                ]
    return $ \e -> case body of
        Left sq -> InSub e sq negated
        Right es -> InList e es negated

-- | 括号里的子查询；对外层列的引用留给语义检查填
subquerySelect :: Parser Subquery
subquerySelect = Subquery <$> queryStatement <*> pure []

-- | 读取带具体类型参数的构造器
constructorCall :: Parser Expr
constructorCall = do
    cid <-
        (TypeConstructorId 5 <$ keyword "list")
            <|> (TypeConstructorId 6 <$ keyword "maybe")
            <|> (TypeConstructorId 7 <$ keyword "tuple")
    arguments <- between (symbol "<") (symbol ">") (sepBy runtimeTypeP (symbol ","))
    values <- between (symbol "(") (symbol ")") (sepBy expr (symbol ","))
    pure (Construct (TypeApply cid arguments) values)

-- | 解析运行时逻辑类型语法
runtimeTypeP :: Parser TypeExpr
runtimeTypeP =
    choice
        [ intType <$ keyword "int"
        , doubleType <$ keyword "double"
        , boolType <$ keyword "bool"
        , stringType <$ keyword "string"
        , stringType <$ keyword "str"
        , stringType <$ keyword "text"
        , listType <$> between (symbol "[") (symbol "]") runtimeTypeP
        , listType <$> (keyword "list" *> runtimeTypeP)
        , maybeType <$> (keyword "maybe" *> runtimeTypeP)
        , tupleType <$> between (symbol "(") (symbol ")") (sepBy runtimeTypeP (symbol ","))
        ]

-- | 读取待绑定的标量函数调用
scalarFunctionCall :: Parser Expr
scalarFunctionCall = do
    name <- identifier
    arguments <- between (symbol "(") (symbol ")") (sepBy expr (symbol ","))
    pure (FunctionCall name arguments)

-- | 聚合调用：名称与节点都由内置函数表给出
aggregateCall :: Parser Expr
aggregateCall = choice (countAll : map named builtinNames)
  where
    -- \| COUNT(*)，没有参数
    countAll = CountAll <$ try (keyword (builtinName BCountAll) *> between (symbol "(") (symbol ")") (symbol "*"))
    -- \| 表里每一个带参数的内置函数
    named (name, builtin) = builtinNode builtin <$> aggArg name
    -- \| 读聚合函数的参数
    aggArg name = try (keyword name *> between (symbol "(") (symbol ")") expr)

-- | 只认字面量，给 DEFAULT 用
literalValue :: Parser Value
literalValue =
    choice
        [ VNull <$ keyword "null"
        , VBool True <$ keyword "TRUE"
        , VBool False <$ keyword "FALSE"
        , do
            negative <- optional (symbol "-")
            value <- numericLiteral
            pure $ case (negative, value) of
                (Just _, VInt n) -> VInt (negate n)
                (Just _, VDecimal n) -> VDecimal (negate n)
                _ -> value
        , VStr <$> stringLit
        ]

-- | 一个排序键：输出序号、列名或表达式
orderItem :: Parser (OrderKey, SortDir)
orderItem = do
    expression <- expr
    dir <- sortDir
    let key = case expression of
            LitInt position -> OrderPosition position
            Col column -> OrderColumn column
            _ -> OrderExpression expression
    return (key, dir)

-- | ORDER BY 的列表
orderByClause :: Parser [(OrderKey, SortDir)]
orderByClause = do
    keyword "order"
    keyword "by"
    sepBy1 orderItem (symbol ",")

-- | GROUP BY 的列表
groupByClause :: Parser [String]
groupByClause = do
    keyword "group"
    keyword "by"
    sepBy1 qualifiedName (symbol ",")

-- | SET 里的一条赋值
assignment :: Parser (String, Expr)
assignment = do
    col <- identifier
    _ <- symbol "="
    e <- expr
    return (col, e)

-- | 保留字清单，别名不许用
reservedWords :: [String]
reservedWords =
    [ "select"
    , "as"
    , "from"
    , "where"
    , "order"
    , "by"
    , "limit"
    , "join"
    , "left"
    , "outer"
    , "inner"
    , "exists"
    , "in"
    , "on"
    , "and"
    , "or"
    , "asc"
    , "desc"
    , "insert"
    , "into"
    , "values"
    , "delete"
    , "update"
    , "set"
    , "create"
    , "table"
    , "index"
    , "drop"
    , "alter"
    , "add"
    , "rename"
    , "to"
    , "column"
    , "user"
    , "identified"
    , "null"
    , "is"
    , "not"
    , "default"
    , "check"
    , "unique"
    , "primary"
    , "key"
    , "auto_increment"
    , "type"
    , "group"
    , "having"
    , "with"
    , "any"
    , "all"
    ]

-- | 别名（不许用保留字）
aliasName :: Parser String
aliasName = try $ do
    name <- identifier
    if map toLower name `elem` reservedWords then empty else return name

-- | 表名 + 可选别名
tableRef :: Parser (Maybe String, String)
tableRef = do
    tbl <- tableName
    let unionClause = keyword "union" *> (keyword "all" <|> keyword "distinct" <|> keyword "select")
    mAlias <- optional ((keyword "as" *> aliasName) <|> (notFollowedBy unionClause *> aliasName))
    return (mAlias, tbl)

-- | 连接类型：内连接 / 左外连接
joinKind :: Parser JoinKind
joinKind =
    try
        ( (keyword "left" *> optional (keyword "outer") *> keyword "join")
            $> LeftJoin
        )
        <|> try ((keyword "inner" *> keyword "join") $> InnerJoin)
        <|> (keyword "join" $> InnerJoin)

-- | FROM 里的一个来源：表或派生表
fromSource :: Parser FromClause
fromSource = fromSubquerySource <|> (uncurry FromTable <$> tableRef)

-- | 派生表：括号里的一条 SELECT，必须有别名
fromSubquerySource :: Parser FromClause
fromSubquerySource = do
    stmt <- between (symbol "(") (symbol ")") queryStatement
    mAlias <- optional ((keyword "as" *> aliasName) <|> aliasName)
    case mAlias of
        Nothing -> fail "FROM subquery needs an alias"
        Just name -> return (FromSubquery Automatic (Just name) stmt)

-- | 一个 JOIN ... ON
joinClause :: Parser (JoinKind, FromClause, Expr)
joinClause = do
    kind <- joinKind
    src <- fromSource
    keyword "on"
    cond <- expr
    return (kind, src, cond)

-- | FROM 子句（可含多个 JOIN）
fromClause :: Parser FromClause
fromClause = do
    src <- fromSource
    joins <- many joinClause
    return (foldl (\acc (k, s, c) -> FromJoin k acc s c) src joins)

-- | SELECT 的列清单
selectList :: Parser [(String, Expr)]
selectList =
    choice
        [ [("*", Col "*")] <$ symbol "*"
        , sepBy1 selectItem (symbol ",")
        ]

-- | 投影项：列名或表达式，可带 AS 别名
selectItem :: Parser (String, Expr)
selectItem = do
    (source, e) <- match expr
    mAlias <- optional (try (keyword "as" *> aliasName))
    pure (fromMaybe (selectItemLabel source e) mAlias, e)

-- | 投影项的默认标签：列用列名，表达式用原文
selectItemLabel :: String -> Expr -> String
selectItemLabel _ (Col c) = c
selectItemLabel source _ = reverse (dropWhile isSpace (reverse source))

-- | 读 CREATE TABLE
createTableStatement :: Parser Statement
createTableStatement = do
    keyword "create"
    keyword "table"
    name <- tableName
    (keys, cols) <- partitionEithers <$> between (symbol "(") (symbol ")") (sepBy1 entry (symbol ","))
    CreateTable name <$> foldM attach cols keys
  where
    entry = (Left <$> try foreignKey) <|> (Right <$> columnDef)
    -- | 表级单列外键与列级声明共享表示
    foreignKey = do
        keyword "foreign" *> keyword "key"
        field <- between (symbol "(") (symbol ")") identifier
        (field,) <$> referenceP
    -- | 拒绝无效或重复指定的子列
    attach cols (field, ref) = case lookup field cols of
        Just col | Nothing <- columnReference col ->
            pure [(key, if key == field then c{columnReference = Just ref} else c) | (key,c) <- cols]
        _ -> fail "unknown or duplicate foreign key column"

-- | 外键默认限制删除，只允许同库单列引用
referenceP :: Parser (String, String, Bool)
referenceP = do
    keyword "references"
    parent <- identifier
    key <- between (symbol "(") (symbol ")") identifier
    cascade <- option False (keyword "on" *> keyword "delete" *> (True <$ keyword "cascade" <|> False <$ keyword "restrict"))
    pure (parent, key, cascade)

-- | 读 DROP TABLE
dropTableStatement :: Parser Statement
dropTableStatement = do
    keyword "drop"
    keyword "table"
    DropTable <$> tableName

-- | 读 CREATE INDEX（列名即索引名）
createIndexStatement :: Parser Statement
createIndexStatement = do
    keyword "create"
    keyword "index"
    keyword "on"
    tbl <- tableName
    col <- between (symbol "(") (symbol ")") identifier
    return (CreateIndex tbl col)

-- | 读 DROP INDEX
dropIndexStatement :: Parser Statement
dropIndexStatement = do
    keyword "drop"
    keyword "index"
    keyword "on"
    tbl <- tableName
    col <- between (symbol "(") (symbol ")") identifier
    return (DropIndex tbl col)

-- | 读 ALTER TABLE 的加列、删列、改名与改属性
alterTableStatement :: Parser Statement
alterTableStatement = do
    keyword "alter"
    keyword "table"
    tbl <- tableName
    choice
        [ do
            keyword "add"
            void (optional (keyword "column"))
            (name, col) <- columnDef
            pure (AddColumn tbl (name, col))
        , do
            keyword "drop"
            void (optional (keyword "column"))
            DropColumn tbl <$> identifier
        , do
            keyword "rename"
            void (optional (keyword "column"))
            old <- identifier
            keyword "to"
            RenameColumn tbl old <$> identifier
        , do
            keyword "alter"
            void (optional (keyword "column"))
            col <- identifier
            choice
                [ AlterColumnType tbl col <$> (keyword "type" *> columnTypeP)
                , try (AlterColumnNull tbl col False <$ (keyword "set" *> keyword "not" *> keyword "null"))
                , try (AlterColumnNull tbl col True <$ (keyword "drop" *> keyword "not" *> keyword "null"))
                , try (AlterColumnDefault tbl col . Just <$> (keyword "set" *> keyword "default" *> literalValue))
                , AlterColumnDefault tbl col Nothing <$ (keyword "drop" *> keyword "default")
                ]
        ]

-- | 读 CREATE USER，口令是明文
createUserStatement :: Parser Statement
createUserStatement = do
    keyword "create"
    keyword "user"
    name <- userName
    CreateUser name <$> identifiedBy

-- | 读 IDENTIFIED BY '口令'
identifiedBy :: Parser String
identifiedBy = do
    keyword "identified"
    keyword "by"
    stringLit

-- | 读 ALTER USER 改口令
alterUserStatement :: Parser Statement
alterUserStatement = do
    keyword "alter"
    keyword "user"
    name <- userName
    (AlterUser name <$> identifiedBy) <|> (AlterIdentity name <$> some identityAttribute)

-- | 读身份属性开关
identityAttribute :: Parser (String, Bool)
identityAttribute =
    choice
        [ ("system_catalog_manager", True) <$ keyword "system_catalog_manager"
        , ("system_catalog_manager", False) <$ keyword "nosystem_catalog_manager"
        , ("login", True) <$ keyword "login"
        , ("login", False) <$ keyword "nologin"
        , ("superuser", True) <$ keyword "superuser"
        , ("superuser", False) <$ keyword "nosuperuser"
        , ("enabled", True) <$ keyword "enabled"
        , ("enabled", False) <$ keyword "disabled"
        ]

-- | 读 ALTER ROLE 属性或口令
alterRoleStatement :: Parser Statement
alterRoleStatement = do
    keyword "alter"
    keyword "role"
    name <- userName
    (AlterUser name <$> identifiedBy) <|> (AlterIdentity name <$> some identityAttribute)

-- | 读 DROP USER
dropUserStatement :: Parser Statement
dropUserStatement = do
    keyword "drop"
    keyword "user"
    DropUser <$> userName

-- | 读 CREATE ROLE
createRoleStatement :: Parser Statement
createRoleStatement = do
    keyword "create"
    keyword "role"
    CreateRole <$> userName

-- | 读 DROP ROLE
dropRoleStatement :: Parser Statement
dropRoleStatement = do
    keyword "drop"
    keyword "role"
    DropRole <$> userName

-- | 权限名，统一收成大写
privilegeName :: Parser String
privilegeName =
    choice
        [ "SELECT" <$ keyword "select"
        , "INSERT" <$ keyword "insert"
        , "UPDATE" <$ keyword "update"
        , "DELETE" <$ keyword "delete"
        , "CONNECT" <$ keyword "connect"
        , "CREATE" <$ keyword "create"
        , "ALL" <$ keyword "all"
        ]

-- | ON 后面的授权对象：* 或一张表
grantObject :: Parser String
grantObject =
    try (("database:" ++) <$> (keyword "database" *> identifier))
        <|> try ((++ ".*") <$> (identifier <* symbol "." <* symbol "*"))
        <|> ("*" <$ symbol "*")
        <|> (optional (keyword "table") *> tableName)

-- | 可选的 WITH GRANT OPTION
grantOption :: Parser Bool
grantOption = (True <$ try (keyword "with" *> keyword "grant" *> keyword "option")) <|> pure False

-- | 读 GRANT：带 ON 的授权限，不带的加角色
grantStatement :: Parser Statement
grantStatement = do
    keyword "grant"
    choice
        [ try $ do
            privs <- sepBy1 privilegeName (symbol ",")
            keyword "on"
            obj <- grantObject
            keyword "to"
            GrantPrivileges privs obj <$> userName <*> grantOption
        , GrantRole <$> userName <*> (keyword "to" *> sepBy1 userName (symbol ","))
        ]

-- | 读 REVOKE：与 GRANT 对称
revokeStatement :: Parser Statement
revokeStatement = do
    keyword "revoke"
    optionOnly <- fromMaybe False <$> optional (True <$ (keyword "grant" *> keyword "option" *> keyword "for"))
    choice
        [ try $ do
            privs <- sepBy1 privilegeName (symbol ",")
            keyword "on"
            obj <- grantObject
            keyword "from"
            (if optionOnly then RevokeGrantOption else RevokePrivileges) privs obj <$> userName
        , if optionOnly then fail "GRANT OPTION FOR requires object privileges" else RevokeRole <$> userName <*> (keyword "from" *> sepBy1 userName (symbol ","))
        ]

-- | 读取命名枚举并复用类型目录
createEnumStatement :: Parser Statement
createEnumStatement = do
    name <- keyword "create" *> keyword "type" *> identifier
    labels <- keyword "as" *> keyword "enum" *> between (symbol "(") (symbol ")") (sepBy1 stringLit (symbol ","))
    if validEnumLabels labels
        then pure (CreateDomain name (DomainDefinition (plainColumn (CEnum (map toLower name) labels)) []))
        else fail "ENUM needs distinct labels of at most 63 UTF-8 bytes without NUL"

-- | 读取领域及其独立约束
createDomainStatement :: Parser Statement
createDomainStatement = do
    name <- keyword "create" *> keyword "domain" *> identifier
    ty <- keyword "as" *> columnTypeP
    modifiers <- many domainConstraint
    pure (CreateDomain name (foldl (flip ($)) (DomainDefinition (plainColumn ty) []) modifiers))

-- | 读取领域属性或 CHECK 条件
domainConstraint :: Parser (DomainDefinition -> DomainDefinition)
domainConstraint =
    choice
        [ try (keyword "not" *> keyword "null") $> domainNull False
        , keyword "null" $> domainNull True
        , keyword "default" *> (domainDefault . Just <$> literalValue)
        , do
            name <- optional (keyword "constraint" *> identifier)
            text <- keyword "check" *> checkText
            pure (domainCheck (fromMaybe "" name) text)
        ]

-- | 设置领域非空声明
domainNull :: Bool -> DomainDefinition -> DomainDefinition
domainNull nullable (DomainDefinition column checks) = DomainDefinition column{columnNullable = nullable} checks

-- | 设置领域默认值
domainDefault :: Maybe Value -> DomainDefinition -> DomainDefinition
domainDefault value (DomainDefinition column checks) = DomainDefinition column{columnDefault = value} checks

-- | 增加领域检查条件
domainCheck :: String -> String -> DomainDefinition -> DomainDefinition
domainCheck name text (DomainDefinition column checks) = DomainDefinition column (checks ++ [(name, text)])

-- | 读取领域约束与默认值变更
alterDomainStatement :: Parser Statement
alterDomainStatement = do
    name <- keyword "alter" *> keyword "domain" *> identifier
    action <-
        choice
            [ keyword "set"
                *> choice
                    [ DomainDefault . Just <$> (keyword "default" *> literalValue)
                    , DomainNullable False <$ (keyword "not" *> keyword "null")
                    ]
            , keyword "drop"
                *> choice
                    [ DomainDefault Nothing <$ keyword "default"
                    , DomainNullable True <$ (keyword "not" *> keyword "null")
                    , DomainDropCheck <$> (keyword "constraint" *> identifier)
                    ]
            , keyword "add"
                *> ( DomainAddCheck
                        <$> optional (keyword "constraint" *> identifier)
                        <*> (keyword "check" *> checkText)
                   )
            ]
    pure (AlterDomain name action)

-- | 建表时的一列：类型后面跟若干约束
columnDef :: Parser (String, Column)
columnDef = do
    name <- identifier
    ty <- columnTypeP
    mods <- many (Left <$> referenceP <|> Right <$> columnConstraint)
    let (refs, constraints) = partitionEithers mods
    when (length refs > 1) (fail "duplicate foreign key column")
    let col = foldl (\c f -> f c) (plainColumn ty) constraints
    return (name, col{columnReference = listToMaybe refs})

-- | 一条列约束
columnConstraint :: Parser (Column -> Column)
columnConstraint =
    choice
        [ try
            ( (keyword "not" *> keyword "null")
                $> (\c -> c{columnNullable = False})
            )
        , keyword "null" $> (\c -> c{columnNullable = True})
        , keyword "auto_increment"
            $> (\c -> c{columnAutoIncrement = True, columnNullable = False})
        , try
            ( (keyword "primary" *> keyword "key")
                $> ( \c ->
                        c
                            { columnPrimaryKey = True
                            , columnUnique = True
                            , columnNullable = False
                            }
                   )
            )
        , keyword "unique" $> (\c -> c{columnUnique = True})
        , keyword "default" *> ((\v c -> c{columnDefault = Just v}) <$> literalValue)
        , keyword "check" *> ((\s c -> c{columnCheck = Just s}) <$> checkText)
        ]

-- | CHECK 后面括号里的表达式原文，交给执行期再解析
checkText :: Parser String
checkText = between (symbol "(") (symbol ")") (match expr) >>= \(source, _) -> pure source

-- | 括号里的长度参数
sizeParen :: Parser Int
sizeParen = try (between (symbol "(") (symbol ")") integer)

-- | 列类型关键字
columnTypeP :: Parser ColumnType
columnTypeP =
    choice
        [ try runtimeColumnType
        , keyword "integer" >> pure CInt
        , keyword "int" >> pure CInt
        , keyword "bigint" >> pure CBigInt
        , keyword "smallint" >> pure CSmallInt
        , keyword "varchar" >> (maybe CStr CVarchar <$> optional sizeParen)
        , keyword "char" >> (maybe (CChar 1) CChar <$> optional sizeParen)
        , keyword "text" >> pure CStr
        , keyword "str" >> pure CStr
        , keyword "boolean" >> pure CBool
        , keyword "bool" >> pure CBool
        , keyword "float" >> pure CFloat
        , keyword "real" >> pure CFloat
        , try ((keyword "double" *> keyword "precision") $> CDouble)
        , keyword "double" >> pure CDouble
        , keyword "decimal" >> decimalType
        , keyword "numeric" >> decimalType
        , keyword "date" >> pure CDate
        , try (keyword "timestamp" *> keyword "with" *> keyword "time" *> keyword "zone") $> CScalar ScalarTimestampTZ
        , try (keyword "timestamp" *> keyword "without" *> keyword "time" *> keyword "zone") $> CTimestamp
        , keyword "timestamp" >> pure CTimestamp
        , try (keyword "time" *> keyword "with" *> keyword "time" *> keyword "zone") $> CScalar ScalarTimeTZ
        , try (keyword "time" *> keyword "without" *> keyword "time" *> keyword "zone") $> CScalar ScalarTime
        , keyword "blob" >> pure CBlob
        , (\name -> fromMaybe (CDomain (map toLower name) CStr) (parseColumnType name)) <$> identifier
        ]

-- | 解析复合列的稳定类型身份
runtimeColumnType :: Parser ColumnType
runtimeColumnType = do
    expression <-
        choice
            [ listType <$> between (symbol "[") (symbol "]") runtimeTypeP
            , listType <$> (keyword "list" *> runtimeTypeP)
            , maybeType <$> (keyword "maybe" *> runtimeTypeP)
            , tupleType <$> between (symbol "(") (symbol ")") (sepBy runtimeTypeP (symbol ","))
            , stringType <$ keyword "string"
            ]
    case resolveType builtinTypes expression of
        Left err -> fail err
        Right descriptor -> pure (CRuntime (descriptorId descriptor))

-- | DECIMAL 的精度与小数位
decimalType :: Parser ColumnType
decimalType = do
    args <- optional (try (between (symbol "(") (symbol ")") decimalArgs))
    pure $ case args of
        Nothing -> CDecimal 10 0
        Just (p, s) -> CDecimal p s

-- | DECIMAL 的精度与小数位参数
decimalArgs :: Parser (Int, Int)
decimalArgs = do
    p <- integer
    s <- fromMaybe 0 <$> optional (symbol "," *> integer)
    pure (p, s)

-- | 读 SELECT
selectStatement :: Parser Statement
selectStatement = do
    keyword "select"
    distinct <- fromMaybe False <$> optional ((True <$ keyword "distinct") <|> (False <$ keyword "all"))
    cols <- selectList
    fromC <- fromMaybe FromUnit <$> optional (keyword "from" *> fromClause)
    mWhere <- optional (keyword "where" *> expr)
    groupBy <- fromMaybe [] <$> optional groupByClause
    having <- optional (keyword "having" *> expr)
    orderBy <- fromMaybe [] <$> optional orderByClause
    mLimit <- optional limitClause
    pure $ (if distinct then SelectDistinct else id) (Select cols fromC mWhere groupBy having orderBy mLimit)

data Definition = Derived Materialization Statement | Work Cte

-- | 按声明顺序展开普通查询，保留递归和写入
withStatement :: Parser Statement
withStatement = do
    keyword "with"
    recursive <- option False (True <$ try (keyword "recursive" <* notFollowedBy (keyword "as" <|> void (symbol "("))))
    defs <- sepBy1 (cteDef recursive) (symbol ",")
    main <- selectStatement <|> dataChange
    either fail return (expandWith defs main)

-- | 解析工作表的初始项、递归项或返回投影
cteDef :: Bool -> Parser (String, [String], Definition)
cteDef recursive = do
    name <- identifier
    cols <- fromMaybe [] <$> optional (between (symbol "(") (symbol ")") (sepBy1 identifier (symbol ",")))
    keyword "as"
    mode <- option Automatic (Materialized <$ keyword "materialized" <|> Inline <$ (keyword "not" *> keyword "materialized"))
    let key = "$cte$" ++ cteKey name
    body <- between (symbol "(") (symbol ")") $ do
        stmt <- queryStatement <|> dataChange
        case stmt of
            _ | readsOnly stmt -> do
                union <- optional (keyword "union" *> option False (True <$ keyword "all" <|> False <$ keyword "distinct"))
                case union of
                    Nothing -> pure (Derived mode stmt)
                    Just keep -> do
                        when (not recursive || mode /= Automatic) (fail "recursive UNION requires WITH RECURSIVE without a materialization hint")
                        Work . Recursive key cols keep stmt <$> selectStatement
            _ -> do
                when (mode /= Automatic) (fail "materialization hints require a SELECT")
                keyword "returning"
                items <- selectList
                when (any (\(_, e) -> hasAggregate e || hasSubquery e) items) (fail "RETURNING expects row expressions")
                case queryTables stmt of
                    target : _ -> pure (Work (Returning key cols stmt (Select items (FromTable Nothing target) Nothing [] Nothing [] Nothing)))
                    [] -> fail "missing write target"
    pure (name, cols, body)

-- | 嵌套查询只允许可展开的普通 WITH
queryStatement :: Parser Statement
queryStatement = selectStatement <|> do
    stmt <- withStatement
    case stmt of
        With{} -> fail "recursive and writable WITH require a top-level statement"
        _ -> pure stmt

-- | 按顺序把每个 CTE 展开成派生表
expandWith :: [(String, [String], Definition)] -> Statement -> Either String Statement
expandWith defs main = go [] [] defs
  where
    -- | 递归名只在递归项和后续子句中可见
    go env work [] = do
        body <- expandStatement env main
        pure (if null work && readsOnly body then body else With (reverse work) body)
    go env work ((name, cols, definition) : rest) = case definition of
        Derived mode body -> do
            when (any ((== "$cte$" ++ key) . cteTable) work) (Left ("WITH: duplicate definition: " ++ name))
            named <- expandStatement env body >>= renameColumns name cols
            go (env ++ [(key, Right (mode, named))]) work rest
        Work def -> do
            when (any ((== key) . fst) env) (Left ("WITH: duplicate definition: " ++ name))
            let next = (key, Left (cteTable def)) : env
            resolved <- case def of
                Recursive table names keep seed step -> do
                    when (key `elem` map cteKey (queryTables seed)) (Left "WITH: recursive reference in anchor")
                    first <- expandStatement env seed
                    loop <- expandStatement next step
                    unless (table `elem` queryTables loop) (Left "WITH: recursive term must reference itself")
                    pure (Recursive table names keep first loop)
                Returning table names write result -> do
                    change <- expandStatement env write
                    pure (Returning table names change result)
            go next (resolved : work) rest
      where
        key = cteKey name

-- | CTE 名不分大小写
cteKey :: String -> String
cteKey = map toLower

-- | CTE 带列清单时改本体的输出名
renameColumns :: String -> [String] -> Statement -> Either String Statement
renameColumns _ [] q = Right q
renameColumns name cols (SelectDistinct q) = SelectDistinct <$> renameColumns name cols q
renameColumns name cols q@Select{selectItems = items} = do
    checkCteArity name cols (map snd items)
    ordering <-
        if all (\(columnName, expression) -> expression == Col columnName) items
            then Right (selectOrderBy q)
            else mapM renameOrder (selectOrderBy q)
    Right q{selectItems = zip cols (map snd items), selectOrderBy = ordering}
  where
    -- \| 列清单同步改写内层排序输出别名
    renameOrder (OrderColumn column, direction) = case [new | ((old, _), new) <- zip items cols, old == column] of
        [] -> Right (OrderColumn column, direction)
        [new] -> Right (OrderColumn new, direction)
        _ -> Left ("WITH: ambiguous ORDER BY alias: " ++ column)
    renameOrder ordering = Right ordering
renameColumns _ _ _ = Left "WITH: a CTE must be a SELECT"

-- | 列清单个数必须和本体输出一致
checkCteArity :: String -> [String] -> [a] -> Either String ()
checkCteArity name cols out
    | length cols == length out = Right ()
    | otherwise = Left ("WITH: column list of " ++ name ++ " does not match its query")

type CteEnv = [(String, Either String (Materialization, Statement))]

-- | 把语句里对 CTE 的引用换成派生表
expandStatement :: CteEnv -> Statement -> Either String Statement
expandStatement env stmt = case stmt of
    InsertQuery target cols source -> InsertQuery target cols <$> expandStatement env source
    Insert target cols rows -> Insert target cols <$> mapM (mapM (expandExpr env)) rows
    Update target assignments condition -> Update target <$> mapM (traverse (expandExpr env)) assignments <*> traverse (expandExpr env) condition
    Delete target condition -> Delete target <$> traverse (expandExpr env) condition
    SelectDistinct q -> SelectDistinct <$> expandStatement env q
    q@Select{selectFrom = fromC, selectItems = items, selectWhere = mWhere} -> do
        fromC' <- expandClause env fromC
        items' <- traverse (\(name, e) -> fmap (name,) (expandExpr env e)) items
        w <- traverse (expandExpr env) mWhere
        having <- traverse (expandExpr env) (selectHaving q)
        ordering <- mapM expandOrder (selectOrderBy q)
        Right q{selectFrom = fromC', selectItems = items', selectWhere = w, selectHaving = having, selectOrderBy = ordering}
    _ -> Right stmt
  where
    -- \| 展开排序表达式中的 CTE 子查询
    expandOrder (OrderExpression expression, direction) = (,) . OrderExpression <$> expandExpr env expression <*> pure direction
    expandOrder ordering = Right ordering

-- | 来源树里的 CTE 引用换成派生表
expandClause :: CteEnv -> FromClause -> Either String FromClause
expandClause env fromC = case fromC of
    FromTable mAlias tbl
        | Just (Left key) <- lookup (cteKey tbl) env -> Right (FromTable (Just (fromMaybe tbl mAlias)) key)
        | Just (Right (mode, body)) <- lookup (cteKey tbl) env -> Right (FromSubquery mode (Just (fromMaybe tbl mAlias)) body)
        | otherwise -> Right fromC
    FromSubquery mode mAlias stmt -> FromSubquery mode mAlias <$> expandStatement env stmt
    FromJoin kind left right cond ->
        FromJoin kind <$> expandClause env left <*> expandClause env right <*> expandExpr env cond
    FromUnit -> Right FromUnit

-- | 表达式里的子查询也要展开
expandExpr :: CteEnv -> Expr -> Either String Expr
expandExpr env e = case e of
    Construct tid arguments -> Construct tid <$> mapM go arguments
    BoundConstruct tid arguments -> BoundConstruct tid <$> mapM go arguments
    FunctionCall name arguments -> FunctionCall name <$> mapM go arguments
    BoundFunction fid tid arguments -> BoundFunction fid tid <$> mapM go arguments
    Add a b -> Add <$> go a <*> go b
    Sub a b -> Sub <$> go a <*> go b
    Mul a b -> Mul <$> go a <*> go b
    Div a b -> Div <$> go a <*> go b
    Gt a b -> Gt <$> go a <*> go b
    Lt a b -> Lt <$> go a <*> go b
    Eq a b -> Eq <$> go a <*> go b
    GtE a b -> GtE <$> go a <*> go b
    LtE a b -> LtE <$> go a <*> go b
    NotEq a b -> NotEq <$> go a <*> go b
    And a b -> And <$> go a <*> go b
    Or a b -> Or <$> go a <*> go b
    Cast ty a -> Cast ty <$> go a
    Neg a -> Neg <$> go a
    IsNull a -> IsNull <$> go a
    IsNotNull a -> IsNotNull <$> go a
    CountOf a -> CountOf <$> go a
    SumOf a -> SumOf <$> go a
    AvgOf a -> AvgOf <$> go a
    MinOf a -> MinOf <$> go a
    MaxOf a -> MaxOf <$> go a
    ScalarSub sq -> ScalarSub <$> goSub sq
    InSub x sq neg -> (\x' sq' -> InSub x' sq' neg) <$> go x <*> goSub sq
    InList x es neg -> (\x' es' -> InList x' es' neg) <$> go x <*> traverse go es
    ExistsSub sq neg -> (`ExistsSub` neg) <$> goSub sq
    QuantCmp op x sq q -> (\x' sq' -> QuantCmp op x' sq' q) <$> go x <*> goSub sq
    _ -> Right e
  where
    -- \| 继续看子表达式
    go = expandExpr env
    -- \| 继续看子查询里的语句
    goSub sq = (\stmt -> sq{subqueryStatement = stmt}) <$> expandStatement env (subqueryStatement sq)

-- | WITH 内接受按查询结果插入
dataChange :: Parser Statement
dataChange = insertInto True <|> updateStatement <|> deleteStatement

-- | 读 INSERT，可一次插多行
insertStatement :: Parser Statement
insertStatement = insertInto False

-- | 普通 INSERT 保留显式列名和 VALUES 语法
insertInto :: Bool -> Parser Statement
insertInto inWith = do
    keyword "INSERT"
    keyword "INTO"
    tbl <- tableName
    let columns = between (symbol "(") (symbol ")") (sepBy1 identifier (symbol ","))
    cols <- if inWith then option [] columns else columns
    let values = Insert tbl cols <$> (keyword "VALUES" *> sepBy1 valueRow (symbol ","))
    if inWith then values <|> (InsertQuery tbl cols <$> selectStatement) else values

-- | 一行值：一对括号里的若干字面量
valueRow :: Parser [Expr]
valueRow = between (symbol "(") (symbol ")") (sepBy1 expr (symbol ","))

-- | 读 DELETE
deleteStatement :: Parser Statement
deleteStatement = do
    keyword "DELETE"
    keyword "FROM"
    tbl <- tableName
    mWhere <- optional (keyword "WHERE" *> expr)
    return (Delete tbl mWhere)

-- | 读 UPDATE
updateStatement :: Parser Statement
updateStatement = do
    keyword "update"
    tbl <- tableName
    keyword "set"
    assigns <- sepBy1 assignment (symbol ",")
    mWhere <- optional (keyword "where" *> expr)
    return (Update tbl assigns mWhere)

-- | 事务控制语句
transactionStatement :: Parser Statement
transactionStatement =
    (beginMode =<< (try (keyword "start" *> keyword "transaction") <|> (keyword "begin" *> void (optional (keyword "transaction")))))
        <|> (CommitTransaction <$ (keyword "commit" *> optional (keyword "transaction")))
        <|> try (RollbackToSavepoint <$> rollbackToName)
        <|> (RollbackTransaction <$ (keyword "rollback" *> optional (keyword "transaction")))
        <|> (Savepoint <$> (keyword "savepoint" *> identifier))
        <|> (ReleaseSavepoint <$> (keyword "release" *> optional (keyword "savepoint") *> identifier))
  where
    -- 解析可选的串行化隔离级别。
    beginMode _ = do
        mode <- optional (keyword "isolation" *> keyword "level" *> keyword "serializable")
        pure (maybe BeginTransaction (const BeginSerializableTransaction) mode)
    -- \| ROLLBACK TO [SAVEPOINT] 名字
    rollbackToName =
        keyword "rollback" *> keyword "to" *> optional (keyword "savepoint") *> identifier

-- | 解析总入口
parseStatement :: String -> Either String Statement
parseStatement input =
    case runParser (sc *> statementP <* sc <* eof) "<query>" input of
        Left err -> Left (safeParseError input err)
        Right q -> Right q
  where
    -- 按序选择语句，避免长串 <|> 在优化时膨胀
    statementP =
        choice
            [ withStatement
            , transactionStatement
            , selectStatement
            , try (CreateDatabase <$> (keyword "create" *> keyword "database" *> identifier))
            , try (DropDatabase <$> (keyword "drop" *> keyword "database" *> identifier))
            , UseDatabase <$> (keyword "use" *> identifier)
            , try (ShowDatabases <$ (keyword "show" *> keyword "databases"))
            , try (ShowDomains <$ (keyword "show" *> keyword "domains"))
            , try createEnumStatement
            , try createDomainStatement
            , try alterDomainStatement
            , try (DropDomain <$> (keyword "drop" *> keyword "domain" *> identifier))
            , try (DropDomain <$> (keyword "drop" *> keyword "type" *> identifier))
            , insertStatement
            , deleteStatement
            , updateStatement
            , try createUserStatement
            , try alterUserStatement
            , try alterRoleStatement
            , try (ShowGrants <$ (keyword "show" *> keyword "grants"))
            , try (ShowRoles <$ (keyword "show" *> keyword "roles"))
            , try dropUserStatement
            , try createRoleStatement
            , try dropRoleStatement
            , try grantStatement
            , try revokeStatement
            , try createIndexStatement
            , try createTableStatement
            , try dropIndexStatement
            , try alterTableStatement
            , dropTableStatement
            ]

-- | 解析一个裸表达式（CHECK 约束原文用）
parseExpression :: String -> Either String Expr
parseExpression input =
    case runParser (sc *> expr <* sc <* eof) "<expr>" input of
        Left err -> Left (safeParseError input err)
        Right e -> Right e

-- | 隐去含口令输入的解析诊断
safeParseError :: String -> ParseErrorBundle String Void -> String
safeParseError input errors
    | any (`isInfixOf` map toLower input) ["password", "identified"] = "syntax error in credential statement (input redacted)"
    | otherwise = errorBundlePretty errors

-- | 表名至多有一个库前缀。
tableName :: Parser String
tableName = do
    first <- identifier
    databaseTable <- optional (symbol "." *> identifier)
    pure (maybe first (\t -> map toLower first ++ "." ++ t) databaseTable)

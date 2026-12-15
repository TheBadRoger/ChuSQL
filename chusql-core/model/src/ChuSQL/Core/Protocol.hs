{-# LANGUAGE OverloadedStrings #-}

module ChuSQL.Core.Protocol (
    SchemaColumn (..),
    Request (..),
    SnapshotSlice (..),
    SnapshotRange (..),
    TxnOp (..),
    Response (..),
    TableInfo (..),
    Account (..),
    QueryResult (..),
    valueToJSON,
    valueFromJSON,
    rowToJSON,
    rowFromJSON,
    queryResultJson,
) where

import ChuSQL.Core.Model (ColumnType (..), Histogram (..), Row, TableIdentity (..), Value (..), coerceValue, validEnumLabels)
import ChuSQL.Core.Runtime (builtinTypes, runtimeFromJSON, runtimeToJSON)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.Scientific (base10Exponent, coefficient, floatingOrInteger, fromFloatDigits, toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Text.Read (readMaybe)

-- 线上协议类型：存储层请求/响应与查询结果集。

-- | 数据字典里一列的线上形状
data SchemaColumn = SchemaColumn
    { scName :: String
    , scType :: String
    , scNullable :: Bool
    , scDefault :: Maybe Value
    , scAutoIncrement :: Bool
    , scPrimaryKey :: Bool
    , scUnique :: Bool
    , scCheck :: Maybe String
    , scReference :: Maybe (String, String, Bool)
    }
    deriving (Show, Eq)

-- | 列编码成 JSON
instance ToJSON SchemaColumn where
    toJSON sc =
        object $
            [ "name" .= scName sc
            , "ty" .= scType sc
            , "nullable" .= scNullable sc
            , "default" .= fmap valueToJSON (scDefault sc)
            , "auto_increment" .= scAutoIncrement sc
            , "primary_key" .= scPrimaryKey sc
            , "unique" .= scUnique sc
            , "check" .= scCheck sc
            ]
            ++ ["references" .= ref | Just ref <- [scReference sc]]

-- | JSON 解回列
instance FromJSON SchemaColumn where
    parseJSON = withObject "SchemaColumn" $ \o -> do
        n <- o .: "name"
        t <- o .: "ty"
        nullable <- o .:? "nullable" .!= True
        defJson <- o .:? "default"
        def <- mapM storedValue defJson
        auto <- o .:? "auto_increment" .!= False
        pk <- o .:? "primary_key" .!= False
        uniq <- o .:? "unique" .!= False
        chk <- o .:? "check"
        SchemaColumn n t nullable def auto pk uniq chk <$> o .:? "references"

-- | 单表快照先按区间筛选，再按原始行序截断
data SnapshotSlice = SnapshotSlice (Maybe SnapshotRange) (Maybe Int) | SnapshotKeys [Int] deriving (Show, Eq)

data SnapshotRange = SnapshotRange String (Maybe (Value, Bool)) (Maybe (Value, Bool)) deriving (Show, Eq)

instance ToJSON SnapshotRange where
    -- | 边界同时携带常量与是否包含端点
    toJSON (SnapshotRange column lo hi) =
        object ["column" .= column, "lo" .= fmap (first valueToJSON) lo, "hi" .= fmap (first valueToJSON) hi]

instance ToJSON SnapshotSlice where
    -- | 省略的范围或行数表示无限制
    toJSON (SnapshotSlice range limit) = object ["range" .= range, "limit" .= limit]
    toJSON (SnapshotKeys ids) = object ["ids" .= ids]

-- | 存储层请求
data Request
    = ReqPing
    | ReqDatabase String String
    | ReqAllCatalog
    | ReqInDatabase String Request
    | ReqAccountsList
    | ReqIdentityInitialize T.Text
    | ReqRoleCreate T.Text
    | ReqCatalogManage Request
    | ReqIdentityAlter T.Text (Maybe Bool) (Maybe Bool) (Maybe Bool) (Maybe Bool)
    | ReqAccountCreate T.Text T.Text
    | ReqAccountReset T.Text T.Text
    | ReqAccountLogin T.Text (Maybe T.Text)
    | ReqAccountDrop T.Text
    | ReqScan String
    | ReqScanColumns String [String]
    | ReqScanShard String (Maybe [String]) Int Int Int
    | ReqInsert String Row
    | ReqInsertBatch String [Row]
    | ReqDeleteKeys String [Int]
    | ReqReplaceAll String [Row]
    | ReqListTables
    | ReqLookupByColumn String String Value
    | ReqRangeByIndex String String (Maybe (Value, Bool)) (Maybe (Value, Bool))
    | ReqDescribeTable String
    | ReqValidateWrite String
    | ReqCreateTable String [SchemaColumn]
    | ReqDropTable String
    | ReqCreateIndex String String
    | ReqDropIndex String String
    | ReqDropColumn String String
    | ReqSchemaSnapshot String
    | ReqReplaceSchema String [SchemaColumn] [Row] (Maybe String)
    | ReqDomainSnapshot
    | ReqDatabaseSnapshot (Maybe String)
    | ReqMvccBegin Bool
    | ReqMvccBeginLazy Bool (Maybe [String])
    | ReqMvccFinishRead String
    | ReqMvccRead (Maybe Int) String [(String, Maybe [String])] (Maybe SnapshotSlice)
    | ReqMvccLock String [TxnOp] [String]
    | ReqMvccPreview String [String] Bool
    | ReqMvccCommit String String
    | ReqMvccRollback String
    | ReqAlterDomain String [SchemaColumn] String
    | ReqListCatalog
    | ReqApplyTransaction [TxnOp]

-- | 事务提交里的一条写操作
data TxnOp
    = TxnUpsert String [Row]
    | TxnDelete String [Int]
    | TxnReplace String [Row]
    | TxnPatch String SnapshotSlice [Row]
    deriving (Show, Eq)

-- | 事务操作编码成 JSON
instance ToJSON TxnOp where
    toJSON (TxnUpsert t rs) =
        object
            [ "op" .= ("upsert" :: T.Text)
            , "table" .= t
            , "rows" .= map rowToJSON rs
            ]
    toJSON (TxnDelete t ks) =
        object
            [ "op" .= ("delete" :: T.Text)
            , "table" .= t
            , "ids" .= ks
            ]
    toJSON (TxnPatch t target rs) =
        object ["op" .= ("patch" :: T.Text), "table" .= t, "target" .= target, "rows" .= map rowToJSON rs]
    toJSON (TxnReplace t rs) =
        object
            [ "op" .= ("replace" :: T.Text)
            , "table" .= t
            , "rows" .= map rowToJSON rs
            ]

-- | 请求编码成 JSON
instance ToJSON Request where
    toJSON (ReqValidateWrite t) = object ["method" .= ("validate_write" :: T.Text), "table" .= t]
    toJSON (ReqDatabase method name) = object ["method" .= method, "database" .= name]
    toJSON ReqAllCatalog = object ["method" .= ("all_catalogs" :: T.Text)]
    toJSON (ReqInDatabase name req) = case toJSON req of
        A.Object fields -> A.Object (KM.insert "database" (A.String (T.pack name)) fields)
        other -> other
    toJSON (ReqCatalogManage command) = object ["method" .= ("catalog_manage" :: T.Text), "command" .= command]
    toJSON ReqAccountsList = object ["method" .= ("accounts_list" :: T.Text)]
    toJSON (ReqIdentityInitialize u) = object ["method" .= ("identity_initialize" :: T.Text), "administrator" .= u]
    toJSON (ReqRoleCreate u) = object ["method" .= ("role_create" :: T.Text), "user" .= u]
    toJSON (ReqIdentityAlter u login super enabled manager) =
        object
            [ "method" .= ("identity_alter" :: T.Text)
            , "user" .= u
            , "can_login" .= login
            , "is_superuser" .= super
            , "enabled" .= enabled
            , "system_catalog_manager" .= manager
            ]
    toJSON (ReqAccountCreate u h) = object ["method" .= ("account_create" :: T.Text), "user" .= u, "password_hash" .= h]
    toJSON (ReqAccountReset u h) = object ["method" .= ("account_reset" :: T.Text), "user" .= u, "password_hash" .= h]
    toJSON (ReqAccountLogin u at) = object ["method" .= ("account_login" :: T.Text), "user" .= u, "at" .= at]
    toJSON (ReqAccountDrop u) = object ["method" .= ("account_drop" :: T.Text), "user" .= u]
    toJSON ReqPing = object ["method" .= ("ping" :: T.Text)]
    toJSON (ReqScan t) = object ["method" .= ("scan" :: T.Text), "table" .= t]
    toJSON (ReqScanColumns t cols) = object ["method" .= ("scan" :: T.Text), "table" .= t, "columns" .= cols]
    toJSON (ReqScanShard t cols shard shards budget) =
        object
            [ "method" .= ("scan_shard" :: T.Text)
            , "table" .= t
            , "columns" .= cols
            , "shard" .= shard
            , "shards" .= shards
            , "byte_limit" .= budget
            ]
    toJSON (ReqInsert t r) =
        object
            [ "method" .= ("insert" :: T.Text)
            , "table" .= t
            , "row" .= rowToJSON r
            ]
    toJSON (ReqInsertBatch t rs) =
        object
            [ "method" .= ("insert_batch" :: T.Text)
            , "table" .= t
            , "rows" .= map rowToJSON rs
            ]
    toJSON (ReqDeleteKeys t ks) =
        object
            [ "method" .= ("delete_keys" :: T.Text)
            , "table" .= t
            , "keys" .= ks
            ]
    toJSON (ReqReplaceAll t rs) =
        object
            [ "method" .= ("replace_all" :: T.Text)
            , "table" .= t
            , "rows" .= map rowToJSON rs
            ]
    toJSON ReqListTables = object ["method" .= ("list_tables" :: T.Text)]
    toJSON (ReqLookupByColumn t c k) =
        object
            [ "method" .= ("lookup_by_index" :: T.Text)
            , "table" .= t
            , "column" .= c
            , "key" .= valueToJSON k
            ]
    toJSON (ReqRangeByIndex t c lo hi) =
        object
            [ "method" .= ("range_by_index" :: T.Text)
            , "table" .= t
            , "column" .= c
            , "lo" .= fmap (valueToJSON . fst) lo
            , "lo_inclusive" .= maybe True snd lo
            , "hi" .= fmap (valueToJSON . fst) hi
            , "hi_inclusive" .= maybe True snd hi
            ]
    toJSON (ReqDescribeTable t) =
        object
            [ "method" .= ("describe_table" :: T.Text)
            , "table" .= t
            ]
    toJSON (ReqCreateTable t cols) =
        object
            [ "method" .= ("create_table" :: T.Text)
            , "table" .= t
            , "columns" .= cols
            ]
    toJSON (ReqDropTable t) =
        object ["method" .= ("drop_table" :: T.Text), "table" .= t]
    toJSON (ReqCreateIndex t c) =
        object
            [ "method" .= ("create_index" :: T.Text)
            , "table" .= t
            , "column" .= c
            ]
    toJSON (ReqDropIndex t c) =
        object
            [ "method" .= ("drop_index" :: T.Text)
            , "table" .= t
            , "column" .= c
            ]
    toJSON (ReqDropColumn t c) =
        object
            [ "method" .= ("drop_column" :: T.Text)
            , "table" .= t
            , "column" .= c
            ]
    toJSON (ReqSchemaSnapshot t) = object ["method" .= ("schema_snapshot" :: T.Text), "table" .= t]
    toJSON (ReqReplaceSchema t cols rs checkpoint) =
        object
            [ "method" .= ("replace_schema" :: T.Text)
            , "table" .= t
            , "columns" .= cols
            , "rows" .= map rowToJSON rs
            , "checkpoint" .= checkpoint
            ]
    toJSON (ReqMvccBegin serializable) = object ["method" .= ("mvcc_begin" :: T.Text), "serializable" .= serializable]
    toJSON (ReqMvccBeginLazy serializable sources) = object $
        ["method" .= ("mvcc_begin" :: T.Text), "serializable" .= serializable, "tables" .= ([] :: [String])]
            ++ ["sources" .= names | Just names <- [sources]]
    toJSON (ReqMvccFinishRead token) = object ["method" .= ("mvcc_finish_read" :: T.Text), "transaction" .= token]
    toJSON (ReqMvccRead budget token tables slice) = object $
        [ "method" .= ("mvcc_read" :: T.Text)
        , "transaction" .= token
        , "tables" .= map fst tables
        , "columns" .= object [K.fromText (T.pack name) .= columns | (name, Just columns) <- tables]
        ]
            ++ ["slice" .= spec | Just spec <- [slice]]
            ++ ["byte_limit" .= bytes | Just bytes <- [budget]]
    toJSON (ReqMvccLock token ops dependencies) = object ["method" .= ("mvcc_lock" :: T.Text), "transaction" .= token, "ops" .= ops, "reads" .= dependencies]
    toJSON (ReqMvccPreview token tables changedOnly) = object ["method" .= ("mvcc_preview" :: T.Text), "transaction" .= token, "tables" .= tables, "changed_only" .= changedOnly]
    toJSON (ReqMvccCommit token checkpoint) = object ["method" .= ("mvcc_commit" :: T.Text), "transaction" .= token, "checkpoint" .= checkpoint, "ops" .= ([] :: [TxnOp])]
    toJSON (ReqMvccRollback token) = object ["method" .= ("mvcc_rollback" :: T.Text), "transaction" .= token]
    toJSON ReqDomainSnapshot = object ["method" .= ("domain_snapshot" :: T.Text)]
    toJSON (ReqDatabaseSnapshot checkpoint) = object ["method" .= ("database_snapshot" :: T.Text), "checkpoint" .= checkpoint]
    toJSON (ReqAlterDomain name columns checkpoint) = object ["method" .= ("alter_domain" :: T.Text), "table" .= name, "columns" .= columns, "checkpoint" .= checkpoint]
    toJSON ReqListCatalog = object ["method" .= ("list_catalog" :: T.Text)]
    toJSON (ReqApplyTransaction ops) =
        object
            [ "method" .= ("apply_transaction" :: T.Text)
            , "ops" .= ops
            ]

-- | 一张表的梗概：列、行数、索引与列统计
data TableInfo = TableInfo
    { tiTable :: String
    , tiColumns :: [SchemaColumn]
    , tiRows :: Int
    , tiIndexes :: [String]
    , tiStats :: [(String, Int, Bool)]
    , tiHistograms :: [(String, Histogram)]
    , tiIdentity :: Maybe TableIdentity
    , tiSchemaVersion :: Maybe Word64
    }
    deriving (Show, Eq)

-- | 表信息编码成 JSON
instance ToJSON TableInfo where
    toJSON info =
        object
            [ "table" .= tiTable info
            , "columns" .= tiColumns info
            , "row_count" .= tiRows info
            , "indexes" .= map (\name -> object ["column" .= name]) (tiIndexes info)
            , "stats" .= map (statJson (tiHistograms info)) (tiStats info)
            , "database_id" .= fmap (\(TableIdentity database _) -> show database) (tiIdentity info)
            , "object_id" .= fmap (\(TableIdentity _ table) -> show table) (tiIdentity info)
            , "schema_version" .= fmap show (tiSchemaVersion info)
            ]
      where
        statJson hists (name, distinct, capped) =
            object (statFields ++ histFields (lookup name hists))
          where
            statFields = ["name" .= name, "distinct" .= distinct, "capped" .= capped]
            histFields Nothing = []
            histFields (Just h) = ["lo" .= histLow h, "hi" .= histHigh h, "hist" .= histBuckets h]

-- | 解码精确且有界的对象编号
parseObjectNumber :: A.Value -> Parser Word64
parseObjectNumber (A.String value)
    | not (T.null value)
    , T.length value <= 20
    , T.all isDigit value
    , Just number <- readMaybe (T.unpack value) :: Maybe Integer
    , number <= toInteger (maxBound :: Word64) =
        pure (fromInteger number)
parseObjectNumber value@(A.Number number)
    | base10Exponent number >= -20, base10Exponent number <= 20 = A.parseJSON value
parseObjectNumber _ = fail "invalid table object identity"

-- | 线上直方图还原；区间或桶缺了就当作没有
histogramFromWire :: Maybe Double -> Maybe Double -> [Int] -> Maybe Histogram
histogramFromWire (Just low) (Just high) counts
    | not (null counts) = Just (Histogram low high counts)
histogramFromWire _ _ _ = Nothing

-- | JSON 解回表信息
instance FromJSON TableInfo where
    parseJSON = withObject "TableInfo" $ \o -> do
        table <- o .: "table"
        columns <- o .: "columns"
        count <- o .: "row_count"
        indexes <- o .:? "indexes" .!= []
        stats <- o .:? "stats" .!= []
        indexColumns <- mapM (withObject "IndexWire" (.: "column")) (indexes :: [A.Value])
        parsed <- mapM parseStat (stats :: [A.Value])
        database <- o .:? "database_id" >>= traverse parseObjectNumber
        tableId <- o .:? "object_id" >>= traverse parseObjectNumber
        version <- o .:? "schema_version" >>= traverse parseObjectNumber
        identity <- case (database, tableId) of
            (Nothing, Nothing) -> pure Nothing
            (Just _, Just 0) -> pure Nothing
            (Just databaseId, Just objectId) | objectId > 0 -> pure (Just (TableIdentity databaseId objectId))
            _ -> fail ("incomplete table object identity: " ++ show (database, tableId))
        let parsedStats = [(name, distinct, capped) | (name, distinct, capped, _) <- parsed]
            parsedHistograms = [(name, h) | (name, _, _, Just h) <- parsed]
        pure
            ( TableInfo
                table
                columns
                count
                indexColumns
                parsedStats
                parsedHistograms
                identity
                (version >>= \v -> if v == 0 then Nothing else Just v)
            )
      where
        parseStat = withObject "ColumnStat" $ \o -> do
            name <- o .: "name"
            distinct <- o .: "distinct"
            capped <- o .:? "capped" .!= False
            low <- o .:? "lo"
            high <- o .:? "hi"
            counts <- o .:? "hist" .!= []
            pure (name, distinct, capped, histogramFromWire low high counts)

-- | 一条账号记录
data Account = Account
    { accountId :: Integer
    , accountUser :: T.Text
    , accountHash :: T.Text
    , accountRevision :: Integer
    , accountRegisteredAt :: T.Text
    , accountLastLoginAt :: Maybe T.Text
    , accountCanLogin :: Bool
    , accountIsSuperuser :: Bool
    , accountEnabled :: Bool
    , accountSystemCatalogManager :: Bool
    }
    deriving (Eq)

-- | 账号的展示：只露账号名与版本号
instance Show Account where
    show a = "Account " ++ show (accountUser a) ++ " revision=" ++ show (accountRevision a)

-- | JSON 解回账号
instance FromJSON Account where
    parseJSON = withObject "Account" $ \o ->
        Account
            <$> o .: "id"
            <*> o .: "user"
            <*> o .: "password_hash"
            <*> o .: "revision"
            <*> o .:? "registered_at" .!= ""
            <*> o .:? "last_login_at"
            <*> o .:? "can_login" .!= True
            <*> o .:? "is_superuser" .!= False
            <*> o .:? "enabled" .!= True
            <*> o .:? "system_catalog_manager" .!= False

-- | 账号编码成 JSON
instance ToJSON Account where
    toJSON a =
        object
            [ "id" .= accountId a
            , "user" .= accountUser a
            , "password_hash" .= accountHash a
            , "revision" .= accountRevision a
            , "registered_at" .= accountRegisteredAt a
            , "last_login_at" .= accountLastLoginAt a
            , "can_login" .= accountCanLogin a
            , "is_superuser" .= accountIsSuperuser a
            , "enabled" .= accountEnabled a
            , "system_catalog_manager" .= accountSystemCatalogManager a
            ]

-- | 存储层响应
data Response
    = RespPong
    | RespAccounts [Account]
    | RespRows [Row]
    | RespSchemaSnapshot [Row] String
    | RespTables [String]
    | RespSchema TableInfo
    | RespNoIndex
    | RespOk
    | RespError String
    | RespCatalog [TableInfo]
    | RespDomainSnapshot [TableInfo] [(String, [Row])] String
    | RespSnapshotUnchanged String
    | RespMvccSnapshot String [TableInfo] [(String, [Row])] String

-- | JSON 解回响应
instance FromJSON Response where
    parseJSON = withObject "Response" $ \o -> do
        status <- o .: "status"
        case status :: T.Text of
            "accounts" -> RespAccounts <$> o .: "accounts"
            "pong" -> pure RespPong
            "ok" -> pure RespOk
            "no_index" -> pure RespNoIndex
            "rows" -> RespRows <$> (o .: "rows" >>= mapM rowFromJSON)
            "schema_snapshot" -> RespSchemaSnapshot <$> (o .: "rows" >>= mapM rowFromJSON) <*> o .: "checkpoint"
            "tables" -> RespTables <$> o .: "tables"
            "error" -> RespError <$> o .: "message"
            "schema" -> RespSchema <$> parseJSON (A.Object o)
            "snapshot_unchanged" -> RespSnapshotUnchanged <$> o .: "checkpoint"
            "mvcc_snapshot" -> do
                schemas <- o .: "schemas"
                tables <- o .: "rows" :: Parser [(String, [A.Value])]
                rows <- mapM (\(name, values) -> (,) name <$> mapM rowFromJSON values) tables
                RespMvccSnapshot <$> o .: "transaction" <*> pure schemas <*> pure rows <*> o .: "checkpoint"
            "domain_snapshot" -> do
                schemas <- o .: "schemas"
                tables <- o .: "rows" :: Parser [(String, [A.Value])]
                rows <- mapM (\(name, values) -> (,) name <$> mapM rowFromJSON values) tables
                RespDomainSnapshot schemas rows <$> o .: "checkpoint"
            "catalog" -> do
                xs <- o .: "schemas" :: Parser [A.Value]
                RespCatalog <$> mapM parseJSON xs
            other -> fail ("unknown status: " ++ T.unpack other)

-- | 值编码成 JSON
valueToJSON :: Value -> A.Value
valueToJSON VNull = A.Null
valueToJSON (VInt n) = A.Number (fromIntegral n)
valueToJSON (VDecimal n) = A.Number n
valueToJSON (VFloat d) = A.Number (fromFloatDigits d)
valueToJSON (VStr s) = A.String (T.pack s)
valueToJSON (VBool b) = A.Bool b
valueToJSON (VEnum name labels label) = object ["__chusql_enum_v1" .= (name, labels, label)]
valueToJSON (VRuntime tid value) = object ["__chusql_runtime_v1" .= runtimeToJSON tid value]

-- | JSON 解回值
valueFromJSON :: A.Value -> Parser Value
valueFromJSON A.Null = pure VNull
valueFromJSON (A.Number n)
    | coefficient n == 0 = pure (VInt 0)
    | base10Exponent n > 308 = fail "numeric value is not finite or exceeds Double range"
    | otherwise = case floatingOrInteger n :: Either Double Integer of
        Right i
            | i >= toInteger (minBound :: Int), i <= toInteger (maxBound :: Int) -> pure (VInt (fromInteger i))
            | base10Exponent n /= 0 -> finiteFloat
            | let d = fromInteger i
            , not (isNaN d || isInfinite d)
            , truncate d == i -> pure (VFloat d)
            | otherwise -> fail "integer value exceeds Int range"
        Left _ -> finiteFloat
  where
    -- \| 浮点形式的数值须能表示为有限 Double
    finiteFloat = case floatingOrInteger n :: Either Double Integer of
        Left d | not (isNaN d || isInfinite d) ->
            if fromFloatDigits d == n then pure (VFloat d) else storedValue (A.Number n)
        Right i
            | let d = fromInteger i
            , not (isNaN d || isInfinite d) -> pure (VFloat d)
        _ -> fail "numeric value is not finite or exceeds Double range"
valueFromJSON (A.String s) = pure (VStr (T.unpack s))
valueFromJSON (A.Bool b) = pure (VBool b)
valueFromJSON (A.Object fields)
    | KM.size fields == 1
    , Just payload <- KM.lookup "__chusql_enum_v1" fields = do
        (name, labels, label) <- A.parseJSON payload
        if not (null name) && validEnumLabels labels
            then either fail pure (coerceValue (CEnum name labels) (VStr label))
            else fail "invalid enum value encoding"
    | KM.size fields == 1
    , Just payload <- KM.lookup "__chusql_runtime_v1" fields =
        either fail (pure . uncurry VRuntime) (runtimeFromJSON builtinTypes payload)
valueFromJSON _ = fail "unsupported value type"

-- | 一行编码成 JSON
rowToJSON :: Row -> A.Value
rowToJSON r =
    A.Object (KM.fromList [(K.fromString k, valueToJSON v) | (k, v) <- r])

-- | 存储行和默认值保留原始数字，列声明决定运算类型
storedValue :: A.Value -> Parser Value
storedValue (A.Number n)
    | base10Exponent n < -1024 || base10Exponent n > 308 = fail "numeric exponent out of range"
    | Just i <- toBoundedInteger n = pure (VInt i)
    | abs (coefficient n) >= 10 ^ (309 - base10Exponent n) = fail "numeric value out of range"
    | otherwise = pure (VDecimal n)
storedValue value = valueFromJSON value

-- | JSON 解回一行
rowFromJSON :: A.Value -> Parser Row
rowFromJSON (A.Object o) = mapM toPair (KM.toList o)
  where
    -- \| 键值对解成一个字段
    toPair (k, v) = do
        val <- storedValue v
        pure (K.toString k, val)
rowFromJSON _ = fail "row must be a JSON object"

-- | 一条语句的结果集：列名与排好的行
data QueryResult = QueryResult
    { qrColumns :: [Text]
    , qrRows :: [[Value]]
    , qrRowCount :: Int
    , qrTruncated :: Bool
    , qrDatabase :: Maybe Text
    }
    deriving (Eq, Show)

-- | JSON 解回结果集
instance FromJSON QueryResult where
    parseJSON = withObject "QueryResult" $ \o -> do
        cols <- o .: "columns"
        rows <- o .: "rows"
        QueryResult cols
            <$> mapM (mapM storedValue) rows
            <*> o .:? "rowCount" .!= 0
            <*> o .:? "truncated" .!= False
            <*> o .:? "database"

-- 输出枚举标签并保留其他结果值。
resultValue :: Value -> A.Value
resultValue (VEnum _ _ label) = A.String (T.pack label)
resultValue value = valueToJSON value

-- | 结果还原成 JSON，与 TCP 结果集共用。
queryResultJson :: QueryResult -> A.Value
queryResultJson result =
    object
        [ "columns" .= qrColumns result
        , "rows" .= map (map resultValue) (qrRows result)
        , "rowCount" .= qrRowCount result
        , "truncated" .= qrTruncated result
        , "database" .= qrDatabase result
        ]

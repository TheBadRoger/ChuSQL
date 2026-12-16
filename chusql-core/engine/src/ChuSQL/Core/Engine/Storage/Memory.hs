{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (runMemoryStorage), runSnapshotQuery) where

import ChuSQL.Core.Engine.Algebra.Sort (sortWithinIO)
import ChuSQL.Core.Engine.ForeignKey (cascadeDelete, checkReferences)
import ChuSQL.Core.Engine.Storage
import ChuSQL.Core.Model
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ReaderT, ask, asks, runReaderT)
import Data.HashSet qualified as HS
import Data.Word (Word64)

-- 内存写入使用纯状态，服务端只读快照允许排序使用临时文件。

newtype SnapshotQuery a = SnapshotQuery (ReaderT Database IO a)
    deriving (Functor, Applicative, Monad)

-- | 查询只读取当前视图，不改变事务状态
runSnapshotQuery :: SnapshotQuery a -> Database -> IO a
runSnapshotQuery (SnapshotQuery action) = runReaderT action

-- | 防止在只读快照中执行写操作
readOnly :: SnapshotQuery (Either String ())
readOnly = pure (Left "read-only query snapshot")

instance MonadStorage SnapshotQuery where
    -- | 快照在查询执行期间不可变
    withSchemaGuard _ action = action
    -- | 读取快照中已加载的表
    scan name = SnapshotQuery (asks (fmap tableRows . (`lookupTable` name)))
    -- | 返回同一事务视图
    snapshot = SnapshotQuery (Right <$> ask)
    -- | 在当前线程完成排序及临时文件清理
    sortQueryRows budget limit spec rows = SnapshotQuery (liftIO (sortWithinIO budget limit spec rows))
    -- | 禁止插入
    insert _ _ = readOnly
    -- | 禁止替换
    replaceAll _ _ = readOnly
    -- | 禁止建表
    createTable _ _ = readOnly
    -- | 禁止删表
    dropTable _ = readOnly
    -- | 禁止删列
    dropColumn _ _ = readOnly
    -- | 禁止替换结构
    replaceSchema _ _ _ = readOnly

newtype MemoryStorage a = MemoryStorage {runMemoryStorage :: Database -> Either String (a, Database)}

instance Functor MemoryStorage where
    fmap f (MemoryStorage m) = MemoryStorage $ \db -> do
        (a, db') <- m db
        Right (f a, db')

instance Applicative MemoryStorage where
    pure x = MemoryStorage $ \db -> Right (x, db)
    MemoryStorage mf <*> MemoryStorage ma = MemoryStorage $ \db -> do
        (f, db1) <- mf db
        (a, db2) <- ma db1
        Right (f a, db2)

instance Monad MemoryStorage where
    MemoryStorage m >>= k = MemoryStorage $ \db -> do
        (a, db') <- m db
        runMemoryStorage (k a) db'

instance MonadStorage MemoryStorage where
    -- | 只有整个复合语句成功才替换内存视图
    withStatementView _ action = MemoryStorage $ \db -> case action db of
        Left err -> Right (Left err, db)
        Right (next, rows) -> Right (Right rows, next)

    -- \| 纯状态视图在求值期间不受外部修改
    withSchemaGuard _ action = action

    -- \| 纯状态写入不受外部结构变更影响
    withWriteSchemaGuard dependencies action = MemoryStorage $ \db -> do
        (result, next) <- runMemoryStorage action db
        case result of
            Left err -> Right (Left err, db)
            Right _ -> do
                checkReferences next (map fst dependencies)
                Right (result, next)

    -- | 先构造全部级联结果，再统一检查外键
    deleteKeys name keys = MemoryStorage $ \db -> do
        _ <- lookupTable db name
        Right (Right (), cascadeDelete name keys db)

    -- \| 全表扫描
    scan t = MemoryStorage $ \db -> do
        tbl <- lookupTable db t
        Right (Right (tableRows tbl), db)

    -- \| 追加一行
    insert t r = insertMany t [r]

    -- \| 整批追加，空批次无需查表
    insertMany _ [] = pure (Right ())
    insertMany t rows = MemoryStorage $ \db -> do
        tbl <- lookupTable db t
        Right (Right (), replaceTable t tbl{tableRows = tableRows tbl ++ rows} db)

    -- \| 整表替换
    replaceAll t rows = MemoryStorage $ \db -> do
        tbl <- lookupTable db t
        Right (Right (), replaceTable t tbl{tableRows = rows} db)

    -- \| 建空表；已存在报错
    createTable name cols = MemoryStorage $ \db ->
        if any ((== name) . fst) db
            then Right (Left ("table already exists: " ++ name), db)
            else Right (Right (), db ++ [(name, Table name cols [] Nothing Nothing (Just 1))])

    -- \| 删表；不存在报错
    dropTable name = MemoryStorage $ \db ->
        if any ((== name) . fst) db
            then Right (Right (), filter ((/= name) . fst) db)
            else Right (Left ("unknown table: " ++ name), db)

    -- \| 删一列：表定义里去掉这一列，每一行里的那一格也一起去掉
    dropColumn name col = MemoryStorage $ \db ->
        case lookup name db of
            Nothing -> Right (Left ("unknown table: " ++ name), db)
            Just tbl ->
                if col `notElem` map fst (tableCols tbl)
                    then Right (Left ("unknown column: " ++ col), db)
                    else do
                        version <- nextSchemaVersion tbl
                        Right
                            ( Right ()
                            , replaceTable
                                name
                                tbl
                                    { tableCols = filter ((/= col) . fst) (tableCols tbl)
                                    , tableRows = map (filter ((/= col) . fst)) (tableRows tbl)
                                    , tableSchemaVersion = Just version
                                    }
                                db
                            )

    -- \| 在同一状态转换内校验并发布领域
    alterDomain name validate = MemoryStorage $ \db -> case validate db of
        Left err -> Right (Left err, db)
        Right cols -> runMemoryStorage (replaceSchema name cols []) db

    -- \| 原样返回当前库
    snapshot = MemoryStorage $ \db -> Right (Right db, db)

    -- \| 返回实时行数与去重统计的无数据结构
    schema = MemoryStorage $ \db -> Right (Right (map describe db), db)
      where
        -- \| 将存储数据汇总为结构统计
        describe (name, table) =
            (name, table{tableRows = [], tableMeta = Just metadata})
          where
            metadata = TableMeta (length (tableRows table)) distinct [] []
            distinct = [columnStatistics column (tableRows table) | (column, _) <- tableCols table]

    -- \| 改表结构：列定义与行一起换
    replaceSchema name cols rows = MemoryStorage $ \db -> case lookup name db of
        Nothing -> Right (Left ("unknown table: " ++ name), db)
        Just tbl -> do
            version <-
                if tableCols tbl == cols
                    then Right (tableSchemaVersion tbl)
                    else Just <$> nextSchemaVersion tbl
            Right (Right (), replaceTable name tbl{tableCols = cols, tableRows = rows, tableSchemaVersion = version} db)

-- | 递增结构版本并拒绝耗尽
nextSchemaVersion :: Table -> Either String Word64
nextSchemaVersion table = case tableSchemaVersion table of
    Just version | version == maxBound -> Left "catalog schema version exhausted"
    Just version -> Right (version + 1)
    Nothing -> Right 1

-- | 对列值去重并限制统计内存
columnStatistics :: String -> [Row] -> (String, Int, Bool)
columnStatistics column rows = go rows HS.empty
  where
    -- \| 累积规范化值，达到上限后停止
    go remaining values
        | HS.size values >= 4096 = (column, 4096, True)
        | otherwise = case remaining of
            [] -> (column, HS.size values, False)
            row : rest -> go rest (maybe values (\v -> HS.insert (canonicalValue v) values) (lookup column row))

-- | 用给定表替换同名表
replaceTable :: String -> Table -> Database -> Database
replaceTable name table =
    map (\(n, t) -> if n == name then (n, table) else (n, t))

module TestSession where

import ChuSQL.Core.Engine (runStatementM)
import ChuSQL.Core.Engine.Storage (MonadStorage (..))
import ChuSQL.Core.Engine.Storage.IPC (closeConnection, getDatabaseName, localStorageLink, runIPCStorage, setDatabaseName, setStorageLink)
import ChuSQL.Core.Engine.Syntax.Parser (parseStatement)
import ChuSQL.Core.Model
import Control.Exception (IOException, finally, try)
import Data.Unique (hashUnique, newUnique)
import System.CPUTime (getCPUTime)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import Test.Hspec

-- 为真实存储测试管理临时库和连接。

-- | 经实际 IPC 解析并执行测试语句
ipcSql :: String -> IO (Either String [Row])
ipcSql sql = case parseStatement sql of
    Left err -> pure (Left err)
    Right statement -> runIPCStorage (runStatementM statement)

-- | 一次进程内存储会话：进程内直连存储动态库
newtype StorageSession = StorageSession
    { dataDir :: FilePath
    }

-- | 写一份只属于这次会话的配置：数据目录与日志级别都从文件走
writeSessionConfig :: FilePath -> IO FilePath
writeSessionConfig dir = do
    let cfgPath = dir ++ ".toml"
        -- TOML 的普通字符串会吃反斜杠，路径统一用正斜杠
        slashed = map (\c -> if c == '\\' then '/' else c) dir
    writeFile
        cfgPath
        ( unlines
            [ "[storage]"
            , "data_dir = \"" ++ slashed ++ "\""
            , "[log]"
            , "level = \"debug\""
            ]
        )
    pure cfgPath

-- | 打开一份存储，并把它装成引擎当前用的链路
openSessionAt :: FilePath -> IO (Either String StorageSession)
openSessionAt dir = do
    cfgPath <- writeSessionConfig dir
    opened <- localStorageLink (Just cfgPath)
    case opened of
        Left e -> pure (Left ("cannot open the chusql_core_storage library: " ++ e))
        Right link -> do
            setStorageLink link
            pure (Right (StorageSession dir))

-- | 用同一份数据目录再开一次（模拟重启）
openSessionIn :: FilePath -> IO ()
openSessionIn dir = openSessionAt dir >>= either fail (const (pure ()))

-- | 每次调用都不同的后缀：CPU 时间加唯一编号
uniqueStamp :: IO String
uniqueStamp = do
    cpu <- getCPUTime
    u <- hashUnique <$> newUnique
    pure (show cpu ++ "-" ++ show u)

-- | 删掉会话的数据目录与配置文件
cleanSessionDir :: FilePath -> IO ()
cleanSessionDir dir = do
    _ <- try (removePathForcibly dir) :: IO (Either IOException ())
    _ <- try (removePathForcibly (dir ++ ".toml")) :: IO (Either IOException ())
    pure ()

-- | 每例独立目录，存储打开失败则测试失败
withTestSession :: (StorageSession -> IO ()) -> IO ()
withTestSession act = do
    tmp <- getTemporaryDirectory
    stamp <- uniqueStamp
    let dir = tmp </> "chusql-hs-IPC" </> stamp
    createDirectoryIfMissing True dir
    opened <- openSessionAt dir
    case opened of
        Left err -> cleanSessionDir dir >> expectationFailure err
        Right session -> act session `finally` (closeConnection >> cleanSessionDir dir)

-- | 语句不带库名，先建好测试库再切进去
withServerEnv :: StorageSession -> IO a -> IO a
withServerEnv _srv act = do
    oldDb <- getDatabaseName
    ensureTestDatabase
    setDatabaseName (Just testDatabase)
    act `finally` setDatabaseName oldDb

-- | IPC 用例使用的库名
testDatabase :: String
testDatabase = "ipctest"

-- | 保证测试库已存在
ensureTestDatabase :: IO ()
ensureTestDatabase = do
    listed <- runIPCStorage listDatabases
    case listed of
        Left e -> fail ("cannot list databases through the storage library: " ++ e)
        Right names
            | testDatabase `elem` names -> pure ()
            | otherwise -> do
                created <- runIPCStorage (createDatabase testDatabase)
                case created of
                    Right () -> pure ()
                    Left e -> fail ("cannot create the test database: " ++ e)

-- | 在隔离的测试库中运行一组操作
withTestDatabase :: IO () -> IO ()
withTestDatabase action = withTestSession (`withServerEnv` action)

module ParallelSpec (spec) where

import ChuSQL.Core.Engine.Algebra.Eval (evalRelOp, evalRelOpM, evalRelOpWithBudgetM)
import ChuSQL.Core.Engine.Algebra.Op (RelOp (..))
import ChuSQL.Core.Engine.Builtin
import ChuSQL.Core.Engine.Error (errorCode)
import ChuSQL.Core.Engine.Parallel (poolRun, workerPool)
import ChuSQL.Core.Engine.Storage (IndexResult (..), MonadStorage (..))
import ChuSQL.Core.Engine.Storage.IPC (runIPCStorage)
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (..), runSnapshotQuery)
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Model
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (ErrorCall, finally, try)
import Control.Monad (replicateM_, void)
import System.Timeout (timeout)
import Test.Hspec
import TestDatabase
import TestSession

-- 查询内存预算、分片与工作线程调度。

-- | 运行查询内存预算、分片与工作线程调度测试
spec :: Spec
spec = do
    describe "query workspace" $ do
        let source = Scan Nothing "users" (Just ["id"])
            -- | 在独立的低预算执行环境中运行计划
            limited bytes plan = do
                (result, _) <- runMemoryStorage (evalRelOpWithBudgetM bytes testDB plan) testDB
                result
            -- | 只接受明确的预算错误
            exceeded = either ((== "query_memory_limit") . errorCode) (const False)

        it "keeps a stable bounded prefix and still checks discarded sort keys" $ do
            let full = BoundSort [(ColumnSlot 0 "id", Desc)] source
                tied = BoundSort [(LitInt 1, Asc)] source
                failing = BoundSort [(Div (LitInt 1) (Sub (Col "id") (LitInt 3)), Asc)] source
            limited 650 full `shouldSatisfy` exceeded
            limited 650 (Limit 1 full) `shouldBe` fmap (take 1) (evalRelOp testDB full)
            limited 650 (Limit 1 tied) `shouldBe` fmap (take 1) (evalRelOp testDB tied)
            limited 650 (Limit 1 failing) `shouldBe` Left "division by zero"
            limited 650 (Limit 0 failing) `shouldBe` Left "division by zero"

        it "merges uneven runs stably and validates late keys before returning a prefix" $ do
            let rows = [[("id", VInt i), ("age", if even i then VNull else VInt (i `mod` 5))] | i <- [1 .. 101]]
                db = [("users", users{tableRows = rows})]
                input = Scan Nothing "users" (Just ["id", "age"])
                tied = BoundSort [(ColumnSlot 1 "age", Desc), (LitInt 1, Asc)] input
                failing = BoundSort [(Div (LitInt 1) (Sub (Col "id") (LitInt 101)), Asc)] input
                -- | 两个整型列约占 19 KiB，余量只够小段
                run plan = runSnapshotQuery (evalRelOpWithBudgetM 22500 db plan) db
            run tied `shouldReturn` evalRelOp db tied
            run (Limit 25 tied) `shouldReturn` fmap (take 25) (evalRelOp db tied)
            run (Limit 25 failing) `shouldReturn` Left "division by zero"
            run (Sort [("age", Asc), ("id", Desc)] input) `shouldReturn` evalRelOp db (Sort [("age", Asc), ("id", Desc)] input)

        it "counts groups and cached CTE rows without retaining a second row list" $ do
            let rows = [[("id", VInt (i `mod` 3))] | i <- [1 .. 90]]
                db = [("users", users{tableRows = rows})]
                -- | 可容纳输入和组头，但放不下第二份输入
                run bytes plan = runSnapshotQuery (evalRelOpWithBudgetM bytes db plan) db
                grouped = Aggregate ["id"] [("n", CountAll)] source
                cached = Aggregate [] [("n", CountAll)] (Derived Materialized (Just "c") source)
            run 11000 grouped `shouldReturn` Right [[("id", VInt i), ("n", VInt 30)] | i <- [1, 2, 0]]
            run 14500 cached `shouldReturn` Right [[("n", VInt 90)]]

        it "charges grouped keys while folding scalar aggregates in input order" $ do
            let aggregates = [("n", CountAll), ("total", SumOf (Col "id")), ("mean", AvgOf (Col "id"))]
                grouped = Aggregate ["id"] aggregates source
            limited 400 (Aggregate [] aggregates source)
                `shouldBe` Right [[("n", VInt 3), ("total", VInt 6), ("mean", VFloat 2)]]
            limited 400 grouped `shouldSatisfy` exceeded
            limited 4096 grouped `shouldBe` evalRelOp testDB grouped
            invokeBuiltinOn BSum 3 id [Right (VStr "bad"), Right VNull, Left "late argument"]
                `shouldBe` Left "late argument"

        it "bounds derived rows and join expansion without leaking into the next query" $ do
            let derived = Derived Automatic Nothing source
                joined = Join InnerJoin (Scan (Just "a") "users" (Just ["id"])) (Scan (Just "b") "users" (Just ["id"])) (LitBool True)
            limited 400 derived `shouldSatisfy` exceeded
            limited 1100 joined `shouldSatisfy` exceeded
            limited 400 source `shouldBe` evalRelOp testDB source
            limited 8192 derived `shouldBe` evalRelOp testDB derived

        it "shares the byte limit across shards and charges variable length data" $ do
            probe <- newProbe bigTable 4
            let ids = Scan Nothing "big" (Just ["id"])
            runProbeStorage (evalRelOpWithBudgetM 335 bigDB ids) probe
                `shouldReturn` Left "query_memory_limit: parallel scan"
            runProbeStorage (evalRelOpWithBudgetM 336 bigDB ids) probe
                `shouldReturn` evalRelOp bigDB ids
            limited 336 (Scan Nothing "users" (Just ["name"])) `shouldSatisfy` exceeded

    describe "ChuSQL.Core.Engine.Parallel (分片调度与分片选择)" $ do
        it "keeps the submission order of finished jobs" $ do
            pool <- workerPool 4
            results <- poolRun pool [delayed 30000 (1 :: Int), delayed 1000 2, delayed 20000 3]
            results `shouldBe` [1, 2, 3]

        it "dispatches every job without waiting for the slow one" $ do
            pool <- workerPool 4
            finished <- timeout 800000 (poolRun pool (replicate 4 (delayed 300000 ())))
            finished `shouldBe` Just (replicate 4 ())

        it "rethrows job failures in the submission order" $ do
            pool <- workerPool 4
            let failed = error "first bad job" :: IO ()
                later = error "second bad job" :: IO ()
            outcome <- try (poolRun pool (pure () : failed : [later])) :: IO (Either ErrorCall [()])
            case outcome of
                Left err -> show err `shouldContain` "first bad job"
                Right _ -> expectationFailure "poolRun returned instead of rethrowing the job failure"

        it "stops probing a missing join index and scans the right side once" $ do
            let extra = [[("id", VInt 4), ("name", VStr "Dan"), ("age", VNull)], [("id", VInt 5), ("name", VStr "Eve"), ("age", VInt 25)]]
                table = users{tableRows = tableRows users ++ extra}
                db = [("users", table)]
                -- | 直接扫描与强制哈希连接应保持相同结果
                joinPlan right = Join LeftJoin (Scan (Just "l") "users" Nothing) right (Eq (Col "l.age") (Col "r.age"))
                expected = evalRelOp db (joinPlan (Derived Automatic (Just "r") (Scan Nothing "users" Nothing)))
            probe <- newProbe table 1
            runProbeStorage (evalRelOpM db (joinPlan (Scan (Just "r") "users" Nothing))) probe `shouldReturn` expected
            recordedCalls probe `shouldReturn` ["scan:users", "lookup:users.age", "scan:users"]

        it "scans a small table in one sequential request" $ do
            probe <- newProbe users 4
            let op = Scan Nothing "users" Nothing
            runProbeStorage (evalRelOpM testDB op) probe `shouldReturn` evalRelOp testDB op
            recordedCalls probe `shouldReturn` ["scan:users"]

        it "splits a large table into the available shards" $ do
            probe <- newProbe bigTable 4
            let op = Scan Nothing "big" Nothing
            runProbeStorage (evalRelOpM bigDB op) probe `shouldReturn` evalRelOp bigDB op
            recordedCalls probe `shouldReturn` ["scan_shards:4:big"]

        it "projects columns through the shard path" $ do
            probe <- newProbe bigTable 3
            let op = Scan Nothing "big" (Just ["name"])
            runProbeStorage (evalRelOpM bigDB op) probe `shouldReturn` evalRelOp bigDB op
            recordedCalls probe `shouldReturn` ["scan_shards:3:big"]

        it "reads shards of one table through the wire" $ withTestDatabase $ do
            let rows = [[("id", VInt i), ("name", VStr ("n" ++ show i))] | i <- [1 .. 400 :: Int]]
            runIPCStorage (insertMany "wide" rows) `shouldReturn` Right ()
            whole <- runIPCStorage (scan "wide")
            fmap length whole `shouldBe` Right 400
            shardRows <- runIPCStorage (scanShards 4 "wide" Nothing)
            shardRows `shouldBe` whole
            rejected <- runIPCStorage (scanShardsWithin 44799 4 "wide" (Just ["id"]))
            either errorCode (const "") rejected `shouldBe` "query_memory_limit"
            fmap (fmap length) (runIPCStorage (scanShardsWithin 44800 4 "wide" (Just ["id"])))
                `shouldReturn` Right 400
            projected <- runIPCStorage (scanShards 4 "wide" (Just ["name"]))
            fmap (map (map fst)) projected `shouldBe` Right (map (const ["name"]) rows)
            fmap (concatMap (map snd)) projected
                `shouldBe` Right (map (VStr . ("n" ++) . show) [1 .. 400 :: Int])

    describe "Worker pool capacity" $ do
        it "grows the existing queue so old references use the additional workers" $ do
            original <- workerPool 4
            _ <- workerPool 8
            started <- newChan
            release <- newEmptyMVar
            finished <- newEmptyMVar
            void (forkIO (poolRun original (replicate 8 (writeChan started () >> readMVar release)) >> putMVar finished ()))
            flip finally (void (tryPutMVar release ())) $ do
                timeout 1000000 (replicateM_ 8 (readChan started)) `shouldReturn` Just ()
                putMVar release ()
                timeout 1000000 (takeMVar finished) `shouldReturn` Just ()

-- | 延时后返回一个值
delayed :: Int -> a -> IO a
delayed micros value = threadDelay micros >> pure value

-- | 造一个记录调用序列的探针
newProbe :: Table -> Int -> IO Probe
newProbe table width = do
    calls <- newMVar []
    pure Probe{probeTable = table, probeCalls = calls, probeWidth = width}

-- | 记一条存储调用
recordCall :: Probe -> String -> IO ()
recordCall probe name = modifyMVar_ (probeCalls probe) (\calls -> pure (calls ++ [name]))

-- | 取回调用序列
recordedCalls :: Probe -> IO [String]
recordedCalls = readMVar . probeCalls

-- | 按列投影（空清单保留行）
projectColumns :: [String] -> [Row] -> [Row]
projectColumns cols = map (\row -> [(c, v) | c <- cols, Just v <- [lookup c row]])

-- | 按行数切成连续分片
rowShards :: Int -> [a] -> [[a]]
rowShards width rows
    | width <= 1 = [rows]
    | otherwise = go rows
  where
    -- \| 每片行数
    chunk = (length rows + width - 1) `div` width
    -- \| 反复切出前一片
    go rest
        | null rest = []
        | otherwise = let (part, more) = splitAt chunk rest in part : go more

-- | 声明 1000 行的大表
bigTable :: Table
bigTable = users{tableName = "big", tableMeta = Just (TableMeta 1000 [("id", 1000, False)] [] ["id"])}

-- | 只装大表的库
bigDB :: Database
bigDB = [("big", bigTable)]

-- | 记录存储调用、按行分片的假存储
data Probe = Probe
    { probeTable :: Table
    , probeCalls :: MVar [String]
    , probeWidth :: Int
    }

-- | 探针单子
newtype ProbeStorage a = ProbeStorage {runProbeStorage :: Probe -> IO a}

instance Functor ProbeStorage where
    fmap f (ProbeStorage act) = ProbeStorage (fmap f . act)

instance Applicative ProbeStorage where
    pure value = ProbeStorage (\_ -> pure value)
    ProbeStorage fn <*> ProbeStorage act = ProbeStorage (\probe -> fn probe <*> act probe)

instance Monad ProbeStorage where
    ProbeStorage act >>= next =
        ProbeStorage (\probe -> act probe >>= \value -> runProbeStorage (next value) probe)

instance MonadStorage ProbeStorage where
    -- \| 测试视图不支持并发结构变更
    withSchemaGuard _ action = action

    -- \| 测试视图不支持并发结构变更
    withWriteSchemaGuard _ action = action
    scan table = ProbeStorage $ \probe -> do
        recordCall probe ("scan:" ++ table)
        pure (Right (tableRows (probeTable probe)))

    scanColumns table columns = ProbeStorage $ \probe -> do
        recordCall probe ("scan_columns:" ++ table)
        pure (Right (projectColumns columns (tableRows (probeTable probe))))

    -- | 记录每次缺索引探测
    lookupByColumn table column _ = ProbeStorage $ \probe -> do
        recordCall probe ("lookup:" ++ table ++ "." ++ column)
        pure (Right NoIndex)

    parallelShards = ProbeStorage (pure . probeWidth)

    scanShards width table columns = ProbeStorage $ \probe -> do
        recordCall probe ("scan_shards:" ++ show width ++ ":" ++ table)
        let rows = maybe id projectColumns columns (tableRows (probeTable probe))
        pure (Right (concat (rowShards width rows)))

    insert _ _ = ProbeStorage (\_ -> pure (Left "probe: insert is not supported"))
    replaceAll _ _ = ProbeStorage (\_ -> pure (Left "probe: replaceAll is not supported"))
    createTable _ _ = ProbeStorage (\_ -> pure (Left "probe: createTable is not supported"))
    dropTable _ = ProbeStorage (\_ -> pure (Left "probe: dropTable is not supported"))
    dropColumn _ _ = ProbeStorage (\_ -> pure (Left "probe: dropColumn is not supported"))
    replaceSchema _ _ _ = ProbeStorage (\_ -> pure (Left "probe: replaceSchema is not supported"))
    snapshot = ProbeStorage (\_ -> pure (Right []))

module ChuSQL.Core.Engine.Algebra.ExternalSort (externalSort) where

import ChuSQL.Core.Engine.Algebra.Budget (charge)
import ChuSQL.Core.Model (Row)
import Control.Exception (bracket, finally, onException)
import Control.Monad (foldM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, except, runExceptT, throwE)
import Data.List (sortBy)
import Data.Vector qualified as V
import Data.Word (Word64)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek, poke)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO
import System.IO.Error (catchIOError, isFullError)
import System.Info (os)

-- 外部稳定排序只写原始行号，比较时复用已校验的表达式和输入值。
-- 两对文件交替读写，每轮处理等宽的相邻有序段，末段可不足一段。

type Tapes = (Handle, Handle)

-- | 先按输入行序校验所有键，再分段排序
externalSort :: Int -> Int -> Maybe Int -> (Row -> Either String key) -> (key -> Int) -> (key -> key -> Ordering) -> [Row] -> IO (Either String [Row])
externalSort budget free limit keys size compareKey rows =
    case layout of
        Left err -> pure (Left err)
        Right (width, buffering) -> catchIOError (withTapes buffering (run width)) failure
  where
    n = length rows
    input = V.fromListN n rows
    count = maybe n (min n . max 0) limit
    -- | 两代行号文件共用查询预算的四分之一
    layout = do
        largest <- foldM measure 1 rows
        _ <- charge "sort temporary space" (budget `div` 4) (16 * n)
        available <- charge "sort positions" free (8 * (n + count))
        _ <- charge "sort merge" available (2 * largest)
        let buffer = min 32768 ((available - 2 * largest) `div` 8)
            width = (available - 4 * buffer) `div` largest
        Right (width, if buffer < 512 then NoBuffering else BlockBuffering (Just buffer))
    -- | 最宽键决定段长和两路归并所需空间
    measure peak row = do
        key <- keys row
        let next = max peak (size key)
        next `seq` Right next
    -- | 文件关闭前读完结果，禁止延迟读取逃逸
    run width source target = runExceptT $ do
        chunks width source 0
        final <- passes width source target
        output <- V.replicateM count (readIndex final >>= rowAt)
        pure (V.toList output)
    -- | 拒绝损坏或截断文件中的越界行号
    rowAt i = maybe (throwE "sort temporary file: invalid position") pure (input V.!? i)
    -- | 每条记录只在当前有序段中保留键
    decorate i = do
        row <- rowAt i
        key <- except (keys row)
        pure (i, key)
    -- | 稳定排序连续段并交替写入两个文件
    chunks width (a, b) start
        | start >= n = pure ()
        | otherwise = do
            batch <- mapM decorate [start .. min n (start + width) - 1]
            mapM_ (writeIndex a . fst) (sortBy compareRecord batch)
            chunks width (b, a) (start + width)
    -- | 相同键按原始输入行序排列
    compareRecord (_, x) (_, y) = compareKey x y
    -- | 每轮将有序段宽度翻倍并重用上一轮文件
    passes width source@(a, b) target = do
        liftIO (mapM_ rewind [a, b])
        if width >= n
            then pure a
            else do
                pairs width source target n
                liftIO (mapM_ reset [a, b])
                passes (2 * width) target source
    -- | 两路同步消耗当前段并交替选择输出
    pairs _ _ _ 0 = pure ()
    pairs width source@(a, b) (out, other) remaining = do
        let left = min width remaining
            right = min width (remaining - left)
        x <- nextHead a left
        y <- nextHead b right
        merge a b out x y
        pairs width source (other, out) (remaining - left - right)
    -- | 段末不提前读取下一段
    nextHead _ 0 = pure Nothing
    nextHead handle left = do
        item <- readIndex handle >>= decorate
        pure (Just (item, left - 1))
    -- | 同键先取左段，保持全局稳定性
    merge _ _ _ Nothing Nothing = pure ()
    merge a b out x y
        | Just (right, rest) <- y
        , maybe True (\(left, _) -> compareRecord left right == GT) x = do
            writeIndex out (fst right)
            next <- nextHead b rest
            merge a b out x next
        | Just (left, rest) <- x = do
            writeIndex out (fst left)
            next <- nextHead a rest
            merge a b out next y
        | otherwise = throwE "sort temporary file: invalid merge"
    -- | 只捕获文件错误，异步取消交给调用方
    failure err = pure (Left (if isFullError err then "sort temporary file: disk full" else "sort temporary file: I/O failure"))

-- | 回到第一段并同步写缓冲
rewind :: Handle -> IO ()
rewind handle = hSeek handle AbsoluteSeek 0

-- | 释放旧段的空间后再写下一轮
reset :: Handle -> IO ()
reset handle = rewind handle >> hSetFileSize handle 0

-- | 查询结束、失败或取消时关闭所有文件
withTapes :: BufferMode -> (Tapes -> Tapes -> IO a) -> IO a
withTapes buffering action = do
    dir <- getTemporaryDirectory
    -- | 支持打开时删除的平台立即移除目录项
    let acquire = do
            (path, handle) <- openBinaryTempFile dir "chusql-sort"
            let close = hClose handle `finally` removeFile path
            hSetBuffering handle buffering `onException` close
            if os == "mingw32"
                then pure (handle, close)
                else do
                    removeFile path `onException` close
                    pure (handle, hClose handle)
        -- | 每个句柄单独保护，后续打开失败也能回收
        tape use = bracket acquire snd (use . fst)
    tape $ \a -> tape $ \b -> tape $ \c -> tape $ \d -> action (a, b) (c, d)

-- | 本进程临时记录固定占八字节
writeIndex :: Handle -> Int -> ExceptT String IO ()
writeIndex handle i = liftIO $ alloca $ \ptr -> do
    poke ptr (fromIntegral i :: Word64)
    hPutBuf handle ptr 8

-- | 读满一条记录，短读明确报错
readIndex :: Handle -> ExceptT String IO Int
readIndex handle = liftIO $ alloca $ \ptr -> do
    bytes <- hGetBuf handle ptr 8
    when (bytes /= 8) (ioError (userError "truncated sort position"))
    fromIntegral <$> (peek ptr :: IO Word64)

{-# LANGUAGE CPP #-}

module Main (main) where

import IpcSpec
import PrivilegeSpec
import TcpSpec
import Test.Hspec (hspec)
import TransactionSpec

-- 汇总各模块的服务端测试。

-- | 按顺序运行服务端测试
main :: IO ()
main = hspec $ do
    wireSpec
    tcpSpec
    tcpServerSpec
    privilegeSpec
    objectPrivilegeSpec
    databaseGateSpec
    transactionSpec
    ipcConcurrencySpec
    identitySpec
#if defined(linux_HOST_OS)
    localRootLoginSpec
#endif

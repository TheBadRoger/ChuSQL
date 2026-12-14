module Main where

import qualified DomainSpec
import qualified JoinSpec
import qualified OptimizerSpec
import qualified ParallelSpec
import qualified QuerySpec
import qualified RuntimeSpec
import qualified ScalarSpec
import qualified StorageSpec
import qualified SyntaxSpec
import qualified ValueSpec
import qualified WriteSpec
import Test.Hspec (hspec)

-- 汇总各模块的引擎测试。

-- | 按主题运行引擎测试
main :: IO ()
main = hspec $ do
    SyntaxSpec.spec
    DomainSpec.spec
    QuerySpec.spec
    JoinSpec.spec
    WriteSpec.spec
    OptimizerSpec.spec
    StorageSpec.spec
    ValueSpec.spec
    ParallelSpec.spec
    RuntimeSpec.spec
    ScalarSpec.spec

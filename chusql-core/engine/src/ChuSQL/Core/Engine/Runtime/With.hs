module ChuSQL.Core.Engine.Runtime.With (executeWith) where

import ChuSQL.Core.Engine.Algebra.Budget (charge, chargeRows, rowBytes)
import ChuSQL.Core.Engine.Runtime.Query (BoundQuery, bindQuery, executeQueryWithBudgetM, queryTypes)
import ChuSQL.Core.Engine.Semantic (checkRecursiveStep, workTable)
import ChuSQL.Core.Engine.Storage.Memory (MemoryStorage (runMemoryStorage))
import ChuSQL.Core.Engine.Syntax.AST
import ChuSQL.Core.Model
import Control.Monad (foldM, zipWithM)
import Data.HashSet qualified as HS

-- 工作表按声明顺序加入语句私有视图。递归项只读取上一轮新增行，
-- 整条语句成功才返回去掉工作表的数据库和最终结果。

type Change = Int -> Database -> Statement -> Either String (Database, [Row])

-- | 用剩余预算执行已经绑定的查询
runPlan :: Int -> Database -> BoundQuery -> Either String [Row]
runPlan budget db plan = runMemoryStorage (executeQueryWithBudgetM budget plan) db >>= fst

-- | 按顺序执行定义和主语句，失败丢弃私有视图
executeWith :: Change -> Int -> Database -> [Cte] -> Statement -> Either String (Database, [String], [Row])
executeWith change budget db defs body = do
    (view, free, _) <- foldM materialize (db, budget, 100000) defs
    let original = filter ((`notElem` map cteTable defs) . fst)
    if readsOnly body
        then do
            plan <- bindQuery view body
            rows <- runPlan free view plan
            pure (original view, map fst (queryTypes plan), rows)
        else do
            (updated, _) <- change free view body
            pure (original updated, [], [])
  where
    -- | 返回行投影仅可读取本次实际受影响的行
    materialize (view, free, left) def@(Returning name _ write result) = do
        (updated, affected) <- change free view write
        target <- case result of
            Select{selectFrom = FromTable _ table} -> fst <$> resolveTable updated table
            _ -> Left "WITH: expected a RETURNING projection"
        let narrowed = [(key, if key == target then table{tableRows = affected} else table) | (key, table) <- updated]
        plan <- bindQuery narrowed result
        table <- workTable def (queryTypes plan)
        rows <- runPlan free narrowed plan
        let named = map (renameRow table) rows
        remaining <- chargeRows "RETURNING" free named
        pure ((name, table{tableRows = named}) : updated, remaining, left)
    materialize (view, free, left) def@(Recursive name _ keep seed step) = do
        initial <- bindQuery view seed
        table <- workTable def (queryTypes initial)
        loop <- bindQuery ((name, table) : view) step
        checkRecursiveStep table (queryTypes loop)
        rows <- runPlan free view initial
        (allRows, space, rest) <- iterateRows view table keep loop free left (map (renameRow table) rows)
        pure ((name, table{tableRows = allRows}) : view, space, rest)

-- | 依照工作表列顺序命名各输出值
renameRow :: Table -> Row -> Row
renameRow table = zipWith (\(name, _) (_, value) -> (name, value)) (tableCols table)

-- | 按轮累积结果，UNION 保留首次出现的完整行
iterateRows :: Database -> Table -> Bool -> BoundQuery -> Int -> Int -> [Row] -> Either String ([Row], Int, Int)
iterateRows db table keep plan = go (0 :: Int) HS.empty []
  where
    -- | 下一轮只装入新增行，空轮自然终止
    go depth seen batches free left rows = do
        (known, reversed, space, rest) <- foldM accept (seen, [], free, left) rows
        case reversed of
            [] -> pure (concat (reverse batches), space, rest)
            _ | depth > 1000 -> Left "recursion_limit: depth exceeds 1000"
            _ -> do
                let delta = reverse reversed
                    view = (tableName table, table{tableRows = delta}) : db
                next <- runPlan space view plan
                converted <- mapM (zipWithM convert (tableCols table)) next
                go (depth + 1) known (delta : batches) space rest converted

    -- | 递归项按初始列类型收值再去重
    convert (name, col) (_, value) = (,) name <$> coerceValue (columnType col) value

    -- | 重复行不占新名额，去重键也计入工作区
    accept (seen, acc, free, left) row
        | not keep && HS.member key seen = Right (seen, acc, free, left)
        | left <= 0 = Left "recursion_limit: rows exceed 100000"
        | otherwise = do
            space <- charge "recursive CTE" free (rowBytes row)
            rest <- if keep then Right space else charge "recursive UNION" space (32 + rowBytes row)
            pure (if keep then seen else HS.insert key seen, row : acc, rest, left - 1)
      where
        key = map (canonicalValue . snd) row

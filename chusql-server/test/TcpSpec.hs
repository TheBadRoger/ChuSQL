{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module TcpSpec (wireSpec, tcpSpec, tcpServerSpec
#if defined(linux_HOST_OS)
    , localRootLoginSpec
#endif
    ) where

import ChuSQL.Core.Engine.Storage.IPC (TableInfo (..))
import ChuSQL.Core.Model (Histogram (..), TableIdentity (..), Value (..))
import ChuSQL.Core.Protocol (SchemaColumn (..))
import ChuSQL.Server.Backend (Backend (..), memoryBackend)
import ChuSQL.Server.Protocol (ClientRequest (..), ServerResponse (..), decodeRequest, encodeResponse)
import ChuSQL.Server.Session (QueryResult (..))
import ChuSQL.Server.TCP (ServerConfig (..), ServerEnv (..), ServerHandle (..), defaultServerConfig, loadServerConfigAt)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newMVar)
import Control.Concurrent.QSem (signalQSem, waitQSem)
import Control.Exception (IOException, bracket, bracket_, try)
import Control.Monad (forM_, void)
import Data.Aeson (decode)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import ServerFixtures
import System.IO (BufferMode (LineBuffering), Handle, IOMode (ReadWriteMode), hClose, hFlush, hSetBuffering, hSetNewlineMode, noNewlineTranslation)
import System.Timeout (timeout)
#if defined(linux_HOST_OS)
import Foreign.C.Types (CInt (..))
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream), connect, defaultProtocol, socket, socketToHandle)
#endif
import Test.Hspec hiding (after, before)
import qualified ChuSQL.Driver.Protocol as Driver
import qualified ChuSQL.Driver.Result as DriverResult
import qualified ChuSQL.Server.Config as Config
import qualified ChuSQL.Server.Settings as Settings
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map

-- 协议编解码、配置、TCP 连接和本机身份验证。

-- | 检查独立驱动兼容性
wireSpec :: Spec
wireSpec = do
    describe "independent driver wire compatibility" $ do
        it "decodes core results without a shared model" $ do
            let result = QueryResult ["large", "amount", "label"] [[VInt 9007199254740993, VDecimal 9007199254740993.125, VStr "中文"]] 1 True (Just "demo")
            Driver.decodeResponse (encodeResponse (RespResult result))
                `shouldBe` Right (Driver.RespResult (DriverResult.QueryResult ["large", "amount", "label"] [[A.Number 9007199254740993, A.Number 9007199254740993.125, A.String "中文"]] 1 True (Just "demo")))
        it "preserves catalog identities and opaque defaults" $ do
            let column = SchemaColumn "id" "int" False (Just (VInt 1)) False True True Nothing Nothing
                info = TableInfo "demo" [column] 0 ["id"] [] [] (Just (TableIdentity 9007199254740993 2)) (Just 3)
            case Driver.decodeResponse (encodeResponse (RespCatalog [info])) of
                Right (Driver.RespCatalog [decoded]) -> A.toJSON decoded `shouldBe` A.toJSON info
                other -> expectationFailure (show other)

-- | 协议与配置的用例
tcpSpec :: Spec
tcpSpec = do
    describe "TCP protocol: decoding a request line" $ do
        it "hello without a protocol number takes the current version" $
            decodeRequest "{\"method\":\"hello\"}" `shouldBe` Right (ReqHello 1)
        it "hello keeps the protocol number the client asked for" $
            decodeRequest "{\"method\":\"hello\",\"protocol\":2}" `shouldBe` Right (ReqHello 2)
        it "method names are case-insensitive" $
            decodeRequest "{\"method\":\"PING\"}" `shouldBe` Right ReqPing
        it "unknown extra fields are ignored" $
            decodeRequest "{\"method\":\"quit\",\"line\":7}" `shouldBe` Right ReqQuit
        it "login without a password is refused" $
            decodeRequest "{\"method\":\"login\",\"user\":\"admin\"}" `shouldBe` Left "login needs both user and password"
        it "query without sql is refused" $
            decodeRequest "{\"method\":\"query\"}" `shouldBe` Left "query needs sql"
        it "an unknown method is named in the error" $
            decodeRequest "{\"method\":\"frobnicate\"}" `shouldBe` Left "unknown method: frobnicate"
        it "a line that is not JSON is a bad request, not a crash" $
            decodeRequest "not json" `shouldBe` Left "request is not valid JSON"

    describe "TCP protocol: encoding a response" $ do
        it "hello carries the protocol version and the server name" $ do
            let value = fromMaybe A.Null (decode (encodeResponse (RespHello 1)))
            asText (at "status" value) `shouldBe` "hello"
            asText (at "server" value) `shouldBe` "chusql-server"
            asInt (at "protocol" value) `shouldBe` 1
        it "login reports the account and whether it is the administrator" $ do
            let value = fromMaybe A.Null (decode (encodeResponse (RespLogin "admin" True)))
            asText (at "user" value) `shouldBe` "admin"
            asBool (at "admin" value) `shouldBe` True
        it "an error carries a code and a message" $ do
            let value = fromMaybe A.Null (decode (encodeResponse (RespError "no_database" "no database selected")))
            asText (at "status" value) `shouldBe` "error"
            asText (at "code" value) `shouldBe` "no_database"
            asText (at "message" value) `shouldBe` "no database selected"
        it "a result set is the command line JSON with a status field added" $ do
            let sample = QueryResult ["id"] [[VInt 1]] 1 False (Just "test")
                value = fromMaybe A.Null (decode (encodeResponse (RespResult sample)))
            asText (at "status" value) `shouldBe` "result"
            map asText (items (at "columns" value)) `shouldBe` ["id"]
            asInt (at "rowCount" value) `shouldBe` 1
            asBool (at "truncated" value) `shouldBe` False
            asText (at "database" value) `shouldBe` "test"

    describe "memory backend: catalog statistics" $ do
        it "reports a histogram for a numeric column" $ do
            db <- newMVar testDb
            let backend = memoryBackend testDatabaseName db
            infos <- beCatalog backend
            case infos of
                Left err -> expectationFailure err
                Right tables -> case [i | i <- tables, tiTable i == "users"] of
                    [] -> expectationFailure "the catalog is missing the users table"
                    (info : _) -> do
                        fmap histLow (lookup "id" (tiHistograms info)) `shouldBe` Just 1
                        fmap histHigh (lookup "id" (tiHistograms info)) `shouldBe` Just 5
                        fmap (sum . histBuckets) (lookup "id" (tiHistograms info)) `shouldBe` Just 5
                        lookup "name" (tiHistograms info) `shouldBe` Nothing

    describe "server config ([server] in settings.toml)" $ do
        it "reads authentication policy and limits from the server section" $ do
            path <- tcpConfigPath "authentication-policy"
            BS.writeFile path "[server]\nlogin_max_attempts = 4\nlogin_window = 99\npassword_min_length = 20\npassword_classes = 3\n"
            config <- Config.loadRuntimeConfigAt path
            Config.rcLoginMaxAttempts config `shouldBe` 4
            Config.rcLoginWindow config `shouldBe` 99
            settings <- Settings.readSettingsFile path
            Map.lookup "password-min-length" settings `shouldBe` Just "20"
            Map.lookup "password-classes" settings `shouldBe` Just "3"
        it "falls back to the defaults when the file has no server section" $ do
            path <- tcpConfigPath "server-default"
            removeIfExists path
            loadServerConfigAt path `shouldReturn` defaultServerConfig
        it "reads listen_host, port, max_message and max_rows" $ do
            path <- tcpConfigPath "server-keys"
            BS.writeFile path "[server]\nlisten_host = \"0.0.0.0\"\nport = 7777\nmax_message = 4096\nmax_rows = 7\n"
            config <- loadServerConfigAt path
            scHost config `shouldBe` "0.0.0.0"
            scPort config `shouldBe` 7777
            scMaxMessage config `shouldBe` 4096
            scMaxRows config `shouldBe` 7
        it "keeps unrelated section keys out of the server config" $ do
            path <- tcpConfigPath "server-other-keys"
            BS.writeFile path "[other]\nport = 8888\n\n[storage]\ndata_dir = \"/tmp/chusql\"\n\n[page]\nsize = 8192\n"
            config <- loadServerConfigAt path
            scPort config `shouldBe` scPort defaultServerConfig
            scMaxRows config `shouldBe` scMaxRows defaultServerConfig

        it "reads the Unix socket path and the local root login switch" $ do
            path <- tcpConfigPath "server-local-login"
            BS.writeFile path "[server]\nsocket = \"/run/chusql/chusql.sock\"\nlocal_root_login = true\n"
            config <- loadServerConfigAt path
            scSocketPath config `shouldBe` Just "/run/chusql/chusql.sock"
            scLocalRootLogin config `shouldBe` True
        it "rejects local root login without a socket" $ do
            path <- tcpConfigPath "server-local-login-bad"
            BS.writeFile path "[server]\nlocal_root_login = true\n"
            loadServerConfigAt path `shouldThrow` anyIOException
        it "reads resource limits and rejects malformed or out-of-range values" $ do
            path <- tcpConfigPath "server-resources"
            BS.writeFile path "[server]\nworker_threads=2\nquery_memory_bytes=8192\nmax_concurrent_queries=2\nmax_connections=32\nconnection_idle=300\ntransaction_idle=60\ntransaction_max=300\n"
            config <- loadServerConfigAt path
            scQueryMemoryBytes config `shouldBe` 8192
            (scWorkerThreads config, scMaxConcurrentQueries config, scMaxConnections config) `shouldBe` (2, 2, 32)
            (scConnectionIdle config, scTransactionIdle config, scTransactionMax config) `shouldBe` (300, 60, 300)
            forM_ ["worker_threads=0", "worker_threads=257", "query_memory_bytes=0", "query_memory_bytes=bad", "max_connections=-1", "transaction_idle=oops", "transaction_max=31536001"] $ \invalid -> do
                BS.writeFile path (BSC.pack ("[server]\n" ++ invalid ++ "\n"))
                loadServerConfigAt path `shouldThrow` anyIOException

-- | 以管理员身份建立账号变更用例的初始状态
withBob :: (ServerHandle -> Handle -> IO ()) -> IO ()
withBob action =
    withTcpServer defaultServerConfig $ \_ handle ->
        withConnection handle $ \admin -> do
            _ <- tcpLogin admin "admin" "s3cret"
            _ <- tcpQuery admin "create user bob identified by 'bob-password-1'"
            action handle admin

-- | 真连 TCP 服务器的用例
tcpServerSpec :: Spec
tcpServerSpec = do
    describe "configurable resource limits" $ do
        it "reports the query limit without affecting other connections or reconnects" $
            withTcpServer defaultServerConfig{scQueryMemoryBytes = 950} $ \_ server -> do
                withConnection server $ \first -> do
                    _ <- tcpLogin first "admin" "s3cret"
                    _ <- tcpQuery first "use test"
                    sorted <- tcpQuery first "select id from users order by id desc"
                    asInt (at "rowCount" sorted) `shouldBe` 5
                    failed <- tcpQuery first "select id from users order by 1/(id-5)"
                    asText (at "code" failed) `shouldBe` "query_error"
                    asText (at "message" failed) `shouldBe` "division by zero"
                    rejected <- tcpQuery first "select id, id+1, id+2 from users order by id"
                    asText (at "code" rejected) `shouldBe` "query_memory_limit"
                    withConnection server $ \other -> do
                        _ <- tcpLogin other "admin" "s3cret"
                        _ <- tcpQuery other "use test"
                        ok <- tcpQuery other "select id from users order by id limit 1"
                        asInt (at "rowCount" ok) `shouldBe` 1
                    retry <- tcpQuery first "select id from users"
                    asInt (at "rowCount" retry) `shouldBe` 5
                withConnection server $ \fresh -> do
                    _ <- tcpLogin fresh "admin" "s3cret"
                    _ <- tcpQuery fresh "use test"
                    ok <- tcpQuery fresh "select count(*) from users"
                    asInt (at "rowCount" ok) `shouldBe` 1
        it "closes excess connections and releases their capacity after disconnect" $
            withTcpServer defaultServerConfig{scMaxConnections = 1} $ \env server -> do
                withConnection server $ \first -> do
                    reply <- tcpTalk first "{\"method\":\"hello\",\"protocol\":1}"
                    asText (at "status" reply) `shouldBe` "hello"
                    withConnection server tcpClosed
                connectionsReleased env
                withConnection server $ \next -> do
                    reply <- tcpTalk next "{\"method\":\"hello\",\"protocol\":1}"
                    asText (at "status" reply) `shouldBe` "hello"
        it "queues queries while allowing COMMIT to release a transaction" $
            withTcpServer defaultServerConfig{scMaxConcurrentQueries = 1} $ \env server ->
                withConnection server $ \writer -> withConnection server $ \reader -> do
                    _ <- tcpLogin writer testRootName testRootPassword
                    _ <- tcpLogin reader testRootName testRootPassword
                    _ <- tcpQuery writer "USE test"
                    _ <- tcpQuery reader "USE test"
                    _ <- tcpQuery writer "BEGIN"
                    slots <- maybe (fail "missing query limiter") pure (srvQuerySlots env)
                    bracket_ (waitQSem slots) (signalQSem slots) $ do
                        BSC.hPutStr reader "{\"method\":\"query\",\"sql\":\"SELECT 1\"}\n"
                        hFlush reader
                        queued <- timeout 100000 (BSC.hGetLine reader)
                        queued `shouldBe` Nothing
                        committed <- tcpQuery writer "COMMIT"
                        asText (at "status" committed) `shouldBe` "result"
                    line <- timeout 1000000 (BSC.hGetLine reader)
                    fmap (at "status" . fromMaybe A.Null . decode . BL.fromStrict) line `shouldBe` Just (A.String "result")
        it "closes idle connections with an explicit timeout response" $
            withTcpServer defaultServerConfig{scConnectionIdle = 1} $ \_ server ->
                withConnection server $ \client -> do
                    line <- timeout 3000000 (BSC.hGetLine client)
                    fmap (at "code" . fromMaybe A.Null . decode . BL.fromStrict) line `shouldBe` Just (A.String "connection_timeout")
                    tcpClosed client
        forM_ [("transaction inactivity", \config -> config{scTransactionIdle = 1}), ("transaction lifetime", \config -> config{scTransactionMax = 1})] $ \(label, limit) ->
            it ("rolls back and closes a connection after " ++ label) $
                withTcpServer (limit defaultServerConfig) $ \_ server -> do
                    withConnection server $ \writer -> do
                        _ <- tcpLogin writer testRootName testRootPassword
                        _ <- tcpQuery writer "USE test"
                        _ <- tcpQuery writer "BEGIN"
                        _ <- tcpQuery writer "INSERT INTO users (id, name, age) VALUES (999, 'expired', 99)"
                        line <- timeout 3000000 (BSC.hGetLine writer)
                        fmap (at "code" . fromMaybe A.Null . decode . BL.fromStrict) line `shouldBe` Just (A.String "transaction_expired")
                        tcpClosed writer
                    withConnection server $ \reader -> do
                        _ <- tcpLogin reader testRootName testRootPassword
                        _ <- tcpQuery reader "USE test"
                        rows <- tcpQuery reader "SELECT id FROM users WHERE id = 999"
                        at "rows" rows `shouldBe` A.toJSON ([] :: [A.Value])

    describe "TCP server: handshake and login" $ do
        it "binds a real port when asked for port 0" $
            withTcpServer defaultServerConfig $ \_ handle ->
                shPort handle `shouldSatisfy` (> 0)
        it "answers hello with the same protocol version" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    reply <- tcpTalk h "{\"method\":\"hello\",\"protocol\":1}"
                    asText (at "status" reply) `shouldBe` "hello"
                    asInt (at "protocol" reply) `shouldBe` 1
        it "still answers a client that connects long after startup" $
            -- 回归点：早先 accept 外面套 timeout 轮询，超时异常会在 accept
            -- 返回后把刚拿到的连接丢掉，只有延迟连接的客户端能撞上
            withTcpServer defaultServerConfig $ \_ handle -> do
                threadDelay 400000
                withConnection handle $ \h -> do
                    reply <- tcpTalk h "{\"method\":\"hello\",\"protocol\":1}"
                    asText (at "status" reply) `shouldBe` "hello"
                    asText (at "server" reply) `shouldBe` "chusql-server"
        it "refuses a protocol version it does not speak" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    reply <- tcpTalk h "{\"method\":\"hello\",\"protocol\":9}"
                    asText (at "code" reply) `shouldBe` "bad_request"
                    asText (at "message" reply) `shouldBe` "unsupported protocol version: 9"
        it "refuses a query before login" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    reply <- tcpQuery h "select * from users"
                    asText (at "status" reply) `shouldBe` "error"
                    asText (at "code" reply) `shouldBe` "unauthorized"
                    asText (at "message" reply) `shouldBe` "sign in first"
        it "signs the administrator in with an empty password until one is set" $
            withTcpServerAs Nothing defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    wrong <- tcpLogin h "admin" "nope"
                    asText (at "code" wrong) `shouldBe` "unauthorized"
                    good <- tcpLogin h "admin" ""
                    asText (at "status" good) `shouldBe` "ok"
                    asBool (at "admin" good) `shouldBe` True
        it "refuses a wrong password and then accepts the right one" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    bad <- tcpLogin h "admin" "wrong"
                    asText (at "status" bad) `shouldBe` "error"
                    asText (at "code" bad) `shouldBe` "unauthorized"
                    good <- tcpLogin h "admin" "s3cret"
                    asText (at "status" good) `shouldBe` "ok"
                    asText (at "user" good) `shouldBe` "admin"
                    asBool (at "admin" good) `shouldBe` True

    describe "TCP server: SQL over the wire" $ do
        it "USE picks a database and the result reports it" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    reply <- tcpQuery h "use test"
                    asText (at "status" reply) `shouldBe` "result"
                    asText (at "database" reply) `shouldBe` "test"
        it "SELECT returns the fixture rows" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    _ <- tcpQuery h "use test"
                    reply <- tcpQuery h "select * from users"
                    asText (at "status" reply) `shouldBe` "result"
                    map asText (items (at "columns" reply)) `shouldBe` ["id", "name", "age"]
                    asInt (at "rowCount" reply) `shouldBe` 5
                    let first = case map items (items (at "rows" reply)) of
                            (r : _) -> r
                            [] -> []
                    length first `shouldBe` 3
                    asInt (fromMaybe A.Null (nth 0 first)) `shouldBe` 1
                    asText (fromMaybe A.Null (nth 1 first)) `shouldBe` "user1"
        it "an unknown table maps to not_found" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    _ <- tcpQuery h "use test"
                    reply <- tcpQuery h "select * from nope"
                    asText (at "code" reply) `shouldBe` "not_found"
        it "a query without a selected database maps to no_database" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    reply <- tcpQuery h "select * from users"
                    asText (at "code" reply) `shouldBe` "no_database"
        it "an empty sql is a bad request" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    reply <- tcpTalk h "{\"method\":\"query\",\"sql\":\"  \"}"
                    asText (at "code" reply) `shouldBe` "bad_request"
                    asText (at "message" reply) `shouldBe` "sql must not be empty"
        it "the row limit truncates the rows but keeps the total count" $
            withTcpServer defaultServerConfig{scMaxRows = 2} $ \_ handle ->
                withConnection handle $ \h -> do
                    _ <- tcpLogin h "admin" "s3cret"
                    _ <- tcpQuery h "use test"
                    reply <- tcpQuery h "select * from users"
                    length (items (at "rows" reply)) `shouldBe` 2
                    asInt (at "rowCount" reply) `shouldBe` 5
                    asBool (at "truncated" reply) `shouldBe` True

    describe "TCP server: framing and lifecycle" $ do
        it "rejects unsupported analysis and local authentication methods" $
            withTcpServer defaultServerConfig $ \_ handle -> withConnection handle $ \h -> do
                forM_ ["sudo_challenge", "sudo_login", "normalization_analyze"] $ \method -> do
                    reply <- tcpTalk h (BL.toStrict (A.encode (A.object ["method" A..= (method :: Text)])))
                    asText (at "code" reply) `shouldBe` "bad_request"
                pong <- tcpTalk h "{\"method\":\"ping\"}"
                asText (at "status" pong) `shouldBe` "pong"
        it "a bad JSON line does not kill the connection" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    bad <- tcpTalk h "not json"
                    asText (at "code" bad) `shouldBe` "bad_request"
                    pong <- tcpTalk h "{\"method\":\"ping\"}"
                    asText (at "status" pong) `shouldBe` "pong"
        it "a line over the message limit is refused as too_large" $
            withTcpServer defaultServerConfig{scMaxMessage = 32} $ \_ handle ->
                withConnection handle $ \h -> do
                    reply <- tcpTalk h (BSC.pack ("{\"method\":\"query\",\"sql\":\"" ++ replicate 40 'a' ++ "\"}"))
                    asText (at "code" reply) `shouldBe` "too_large"
                    tcpClosed h
        it "returns one complete error and closes with unread chunks and a queued ping" $
            withTcpServer defaultServerConfig{scMaxMessage = 32} $ \_ handle ->
                withConnection handle $ \h -> do
                    BSC.hPutStr h (BSC.replicate 16384 'a' <> "\n{\"method\":\"ping\"}\n")
                    hFlush h
                    line <- timeout 1000000 (BSC.hGetLine h)
                    fmap (Driver.decodeResponse . BL.fromStrict) line
                        `shouldBe` Just (Right (Driver.RespError "too_large" "request line too large"))
                    tcpClosed h
        it "refuses oversized input and releases capacity without a newline or client close" $
            withTcpServer defaultServerConfig{scMaxMessage = 32} $ \env handle ->
                withConnection handle $ \h -> do
                    BSC.hPutStr h (BSC.replicate 33 'a')
                    hFlush h
                    line <- timeout 1000000 (BSC.hGetLine h)
                    case line of
                        Nothing -> expectationFailure "oversized input waited for a newline"
                        Just raw -> asText (at "code" (fromMaybe A.Null (decode (BL.fromStrict raw)))) `shouldBe` "too_large"
                    tcpClosed h
                    connectionsReleased env
        it "accepts exact-limit CRLF frames and preserves pipelined requests" $
            withTcpServer defaultServerConfig{scMaxMessage = 17} $ \_ handle ->
                withConnection handle $ \h -> do
                    BSC.hPutStr h "{\"method\":\"ping\"}\r\n{\"method\":\"quit\"}\n"
                    hFlush h
                    forM_ ["pong", "bye"] $ \expected -> do
                        raw <- timeout 1000000 (BSC.hGetLine h)
                        fmap (asText . at "status" . fromMaybe A.Null . decode . BL.fromStrict) raw `shouldBe` Just expected
                    tcpClosed h
        it "ping answers pong and quit closes the connection" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    pong <- tcpTalk h "{\"method\":\"ping\"}"
                    asText (at "status" pong) `shouldBe` "pong"
                    bye <- tcpTalk h "{\"method\":\"quit\"}"
                    asText (at "status" bye) `shouldBe` "bye"
                    tcpClosed h
        it "one connection is one session" $
            withTcpServer defaultServerConfig $ \_ handle ->
                withConnection handle $ \h -> do
                    reply <- tcpLogin h "admin" "s3cret"
                    asText (at "status" reply) `shouldBe` "ok"
                    withConnection handle $ \other -> do
                        blocked <- tcpQuery other "select * from users"
                        asText (at "code" blocked) `shouldBe` "unauthorized"

    describe "TCP server: account changes drop live sessions" $ do
        it "disconnects a member whose role was revoked" $
            withBob $ \handle admin -> do
                _ <- tcpQuery admin "create role reader"
                _ <- tcpQuery admin "use test"
                _ <- tcpQuery admin "grant select on users to reader"
                _ <- tcpQuery admin "grant reader to bob"
                withConnection handle $ \bob -> do
                    _ <- tcpLogin bob "bob" "bob-password-1"
                    _ <- tcpQuery bob "use test"
                    allowed <- tcpQuery bob "select name from users"
                    asText (at "status" allowed) `shouldBe` "result"
                    _ <- tcpQuery admin "revoke reader from bob"
                    refused <- tcpQuery bob "select name from users"
                    asText (at "code" refused) `shouldBe` "unauthorized"
                    tcpClosed bob
        it "disconnects every member of a role that was dropped" $
            withBob $ \handle admin -> do
                _ <- tcpQuery admin "create role reader"
                _ <- tcpQuery admin "grant reader to bob"
                withConnection handle $ \bob -> do
                    _ <- tcpLogin bob "bob" "bob-password-1"
                    _ <- tcpQuery admin "drop role reader"
                    refused <- tcpQuery bob "use test"
                    asText (at "code" refused) `shouldBe` "unauthorized"
                    tcpClosed bob
        it "disconnects an account whose password was reset" $
            withBob $ \handle admin -> do
                withConnection handle $ \bob -> do
                    _ <- tcpLogin bob "bob" "bob-password-1"
                    _ <- tcpQuery admin "alter user bob identified by 'bob-password-2'"
                    refused <- tcpQuery bob "use test"
                    asText (at "code" refused) `shouldBe` "unauthorized"
                    tcpClosed bob
                withConnection handle $ \again -> do
                    relogin <- tcpLogin again "bob" "bob-password-2"
                    asText (at "status" relogin) `shouldBe` "ok"
        it "disconnects an account that was dropped" $
            withBob $ \handle admin -> do
                withConnection handle $ \bob -> do
                    _ <- tcpLogin bob "bob" "bob-password-1"
                    _ <- tcpQuery admin "drop user bob"
                    refused <- tcpQuery bob "use test"
                    asText (at "code" refused) `shouldBe` "unauthorized"
                    tcpClosed bob
        it "leaves the connections of untouched accounts alone" $
            withBob $ \handle admin -> do
                withConnection handle $ \bob -> do
                    _ <- tcpLogin bob "bob" "bob-password-1"
                    _ <- tcpQuery admin "create user carol identified by 'carol-password-1'"
                    _ <- tcpQuery admin "alter user carol identified by 'carol-password-2'"
                    still <- tcpQuery bob "use test"
                    asText (at "status" still) `shouldBe` "result"

#if defined(linux_HOST_OS)
-- | 起带 Unix socket 的测试服务器
withUnixTcpServer :: Bool -> (ServerEnv -> ServerHandle -> IO a) -> IO a
withUnixTcpServer enabled body = do
    sockPath <- tempSettingsPath "login.sock"
    removeIfExists sockPath
    withTcpServerAs (Just testRootPassword) defaultServerConfig{scPort = 0, scSocketPath = Just sockPath, scLocalRootLogin = enabled} $ \env handle -> do
        shSocketPath handle `shouldBe` Just sockPath
        body env handle

-- | 连 Unix socket 并配成行缓冲句柄
withUnixConnection :: ServerHandle -> (Handle -> IO a) -> IO a
withUnixConnection handle = bracket open closeQuietly
  where
    -- \| 关连接，忽略异常
    closeQuietly h = void (try (hClose h) :: IO (Either IOException ()))
    -- \| 建 Unix socket 连接
    open = case shSocketPath handle of
        Nothing -> ioError (userError "test server has no Unix socket")
        Just path -> do
            sock <- socket AF_UNIX Stream defaultProtocol
            connect sock (SockAddrUnix path)
            h <- socketToHandle sock ReadWriteMode
            hSetBuffering h LineBuffering
            hSetNewlineMode h noNewlineTranslation
            pure h

-- | 非 root 进程验证不了本机 root 身份，跳过
requiresRoot :: IO () -> IO ()
requiresRoot action = do
    euid <- c_geteuid
    if euid == 0 then action else pendingWith "requires root"

foreign import ccall unsafe "geteuid"
    c_geteuid :: IO CInt

-- | 本机 root 免口令登录的用例
localRootLoginSpec :: Spec
localRootLoginSpec = describe "local root login over a Unix socket" $ do
    it "signs in as root with an empty password over the socket" $ requiresRoot $
        withUnixTcpServer True $ \_ handle -> withUnixConnection handle $ \h -> do
            signed <- tcpLogin h testRootName ""
            asText (at "status" signed) `shouldBe` "ok"
            asText (at "user" signed) `shouldBe` testRootName
            asBool (at "admin" signed) `shouldBe` True
            pong <- tcpTalk h "{\"method\":\"ping\"}"
            asText (at "status" pong) `shouldBe` "pong"
    it "does not apply the empty password to TCP" $ requiresRoot $
        withUnixTcpServer True $ \_ handle -> withConnection handle $ \h -> do
            refused <- tcpLogin h testRootName ""
            asText (at "code" refused) `shouldBe` "unauthorized"
    it "keeps the password required when the switch is off" $ requiresRoot $
        withUnixTcpServer False $ \_ handle -> withUnixConnection handle $ \h -> do
            refused <- tcpLogin h testRootName ""
            asText (at "code" refused) `shouldBe` "unauthorized"
#endif

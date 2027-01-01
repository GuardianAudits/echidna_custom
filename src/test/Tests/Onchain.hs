module Tests.Onchain (onchainTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import Network.Socket qualified as Socket
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM.Fetch qualified as Fetch

import Common (emptyEnv, testConfig)
import Echidna ()
import Echidna.Onchain (fetchWithFallbacks, hideRpc, rpcEndpointLabel, rpcFailureCooldown, safeFetchSlotFrom, shortRpcId)
import Echidna.Types.Config (Env(..))
import Echidna.UI.Report (ppRpcWaits)

onchainTests :: TestTree
onchainTests = testGroup "On-chain RPC"
  [ testCase "rotates away from a failed RPC URL across calls" $ do
      nonce <- Text.pack . show <$> getPOSIXTime
      let primary = "https://primary.example/" <> nonce
          fallback = "https://fallback.example/" <> nonce
          urls = [primary, fallback]
      attempts <- newIORef []
      waits <- newIORef 0

      first <- fetchWithFallbacks waits urls $ \url -> do
        modifyIORef' attempts (<> [url])
        if url == primary
          then pure $ Fetch.FetchError "connection reset by peer"
          else pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh

      assertFetchSuccess first
      assertEqual "first call should try primary then fallback" urls =<< readIORef attempts

      writeIORef attempts []
      second <- fetchWithFallbacks waits urls $ \url -> do
        modifyIORef' attempts (<> [url])
        pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh

      assertFetchSuccess second
      assertEqual "cooled primary should be skipped on the next call" [fallback] =<< readIORef attempts

  , testCase "a fetch that throws moves on to the fallback" $ do
      nonce <- Text.pack . show <$> getPOSIXTime
      waits <- newIORef 0
      let primary = "https://throws.example/" <> nonce
      result <- fetchWithFallbacks waits [primary, "https://works.example/" <> nonce] $ \url ->
        if url == primary then ioError (userError "no route") else pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh
      assertFetchSuccess result

  , testCase "a call waits until an RPC answers, and the status line says so" $ do
      nonce <- Text.pack . show <$> getPOSIXTime
      env <- emptyEnv testConfig
      attempts <- newIORef (0 :: Int)
      result <- fetchWithFallbacks env.rpcWaits ["https://silent.example/" <> nonce] $ \_ -> do
        modifyIORef' attempts (+ 1)
        tried <- readIORef attempts
        pure $ if tried == 1 then Fetch.FetchError "no answer" else Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh
      assertFetchSuccess result
      readIORef env.rpcWaits >>= assertEqual "waits" 1
      ppRpcWaits env >>= assertEqual "status line" ", waits because no RPC answered: 1"

  , testCase "an interrupted fetch ends in time and says nothing about the URL" $
      -- a server that takes requests and never answers
      bracket silentServer Socket.close $ \server -> do
        port <- Socket.socketPort server
        nonce <- Text.pack . show <$> getPOSIXTime
        session <- Fetch.mkSession Nothing (Just 1)
        waits <- newIORef 0
        let primary = "http://127.0.0.1:" <> Text.pack (show port) <> "/" <> nonce
            urls = [primary, "https://unused.example/" <> nonce]
        begin <- getMonotonicTime
        result <- timeout 500000 $ safeFetchSlotFrom waits session (Fetch.BlockNumber 1) urls 0x1234 0
        end <- getMonotonicTime
        assertBool "interrupted" $ null (() <$ result)
        assertBool "in time" $ end - begin < 3

        -- the same with a kill instead of a timeout
        started <- newEmptyMVar
        thread <- async $ fetchWithFallbacks waits urls $ \_ -> do
          putMVar started ()
          threadDelay 20000000
          pure $ Fetch.FetchSuccess ("late" :: Text) Fetch.Fresh
        takeMVar started
        timeout 3000000 (cancel thread) >>= assertEqual "killed at once" (Just ())

        attempts <- newIORef []
        after <- fetchWithFallbacks waits urls $ \url -> do
          modifyIORef' attempts (<> [url])
          pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh
        assertFetchSuccess after
        assertEqual "no cooldown for the interrupted URL" [primary] =<< readIORef attempts

  , testCase "an endpoint that refuses the key is left alone for long" $ do
      let refused = "HttpExceptionRequest Request { host = \"rpc.example\" } (StatusCodeException (Response {responseStatus = Status {statusCode = 401, statusMessage = \"Unauthorized\"}}) \"Access token missing or invalid\")"
      assertEqual "refused" 3600 $ rpcFailureCooldown refused
      assertEqual "forbidden" 3600 $ rpcFailureCooldown "Status {statusCode = 403, statusMessage = \"Forbidden\"}"
      assertEqual "the monthly limit" 86400 $ rpcFailureCooldown "statusCode = 429 Monthly capacity limit exceeded"
      assertEqual "too many requests" 600 $ rpcFailureCooldown "Status {statusCode = 429, statusMessage = \"Too Many Requests\"}"
      assertEqual "anything else" 30 $ rpcFailureCooldown "connection reset by peer"

  , testCase "RPC addresses stay out of error messages" $ do
      let check urls text expected = hideRpc urls text @?= expected
      check ["https://rpc.example/v2/s3cretkey?key=abcdefgh"]
        "Request { host = \"rpc.example\" path = \"/v2/s3cretkey\" queryString = \"?key=abcdefgh\" } at https://rpc.example/v2/s3cretkey?key=abcdefgh: refused"
        "Request { host = \"<rpc>\" path = \"<rpc>\" queryString = \"<rpc>\" } at <rpc>: refused"
      check ["https://user:s3cret@rpc.example/"] "user:s3cret@rpc.example refused, Basic s3cret" "<rpc> refused, Basic <rpc>"
      check ["rpc.example:8545/s3cretkey"] "cannot connect to rpc.example:8545, key s3cretkey" "cannot connect to <rpc>, key <rpc>"
      check ["http://[2001:db8::1]:8545/s3cretkey"] "no route to 2001:db8::1, port 8545" "no route to <rpc>, port 8545"
      check ["https://RPC.example/s3cretkey"] "rpc.example: unknown" "<rpc>: unknown"
      check ["https://rpc.example"] "ReturnDataOutOfBounds" "ReturnDataOutOfBounds"
  , testCase "the name of an endpoint has no address" $
      rpcEndpointLabel ["https://user:s3cret@rpc.example/"] "https://user:s3cret@rpc.example/" @?= "upstream #1 id=rpc-" <> shortRpcId "https://user:s3cret@rpc.example/"
  ]
  where
  silentServer = do
    socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    Socket.bind socket (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    socket <$ Socket.listen socket 5

assertFetchSuccess :: Fetch.FetchResult Text -> IO ()
assertFetchSuccess (Fetch.FetchSuccess "ok" _) = pure ()
assertFetchSuccess _ = assertFailure "expected FetchSuccess"

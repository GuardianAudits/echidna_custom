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
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import EVM.Fetch qualified as Fetch

import Echidna ()
import Echidna.Onchain (fetchWithFallbacks, redactRpcPaths, rpcFailureCooldown, safeFetchSlotFrom)

onchainTests :: TestTree
onchainTests = testGroup "On-chain RPC"
  [ testCase "rotates away from a failed RPC URL across calls" $ do
      nonce <- Text.pack . show <$> getPOSIXTime
      let primary = "https://primary.example/" <> nonce
          fallback = "https://fallback.example/" <> nonce
          urls = [primary, fallback]
      attempts <- newIORef []

      first <- fetchWithFallbacks urls $ \url -> do
        modifyIORef' attempts (<> [url])
        if url == primary
          then pure $ Fetch.FetchError "connection reset by peer"
          else pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh

      assertFetchSuccess first
      assertEqual "first call should try primary then fallback" urls =<< readIORef attempts

      writeIORef attempts []
      second <- fetchWithFallbacks urls $ \url -> do
        modifyIORef' attempts (<> [url])
        pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh

      assertFetchSuccess second
      assertEqual "cooled primary should be skipped on the next call" [fallback] =<< readIORef attempts

  , testCase "a fetch that throws moves on to the fallback" $ do
      nonce <- Text.pack . show <$> getPOSIXTime
      let primary = "https://throws.example/" <> nonce
      result <- fetchWithFallbacks [primary, "https://works.example/" <> nonce] $ \url ->
        if url == primary then ioError (userError "no route") else pure $ Fetch.FetchSuccess ("ok" :: Text) Fetch.Fresh
      assertFetchSuccess result

  , testCase "an interrupted fetch ends in time and says nothing about the URL" $
      -- a server that takes requests and never answers
      bracket silentServer Socket.close $ \server -> do
        port <- Socket.socketPort server
        nonce <- Text.pack . show <$> getPOSIXTime
        session <- Fetch.mkSession Nothing (Just 1)
        let primary = "http://127.0.0.1:" <> Text.pack (show port) <> "/" <> nonce
            urls = [primary, "https://unused.example/" <> nonce]
        begin <- getMonotonicTime
        result <- timeout 500000 $ safeFetchSlotFrom session (Fetch.BlockNumber 1) urls 0x1234 0
        end <- getMonotonicTime
        assertBool "interrupted" $ null (() <$ result)
        assertBool "in time" $ end - begin < 3

        -- the same with a kill instead of a timeout
        started <- newEmptyMVar
        thread <- async $ fetchWithFallbacks urls $ \_ -> do
          putMVar started ()
          threadDelay 20000000
          pure $ Fetch.FetchSuccess ("late" :: Text) Fetch.Fresh
        takeMVar started
        timeout 3000000 (cancel thread) >>= assertEqual "killed at once" (Just ())

        attempts <- newIORef []
        after <- fetchWithFallbacks urls $ \url -> do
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

  , testCase "keys in URLs stay out of error messages" $ do
      let shown = redactRpcPaths ["https://rpc.example/v2/s3cret?key=abc"]
            "Request { path = \"/v2/s3cret\" queryString = \"?key=abc\" } at https://rpc.example/v2/s3cret?key=abc"
      assertBool (Text.unpack shown) $ not $ any (`Text.isInfixOf` shown) ["s3cret", "abc"]
      assertBool "the host stays" $ "https://rpc.example/" `Text.isInfixOf` shown
  ]
  where
  silentServer = do
    socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    Socket.bind socket (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    socket <$ Socket.listen socket 5

assertFetchSuccess :: Fetch.FetchResult Text -> IO ()
assertFetchSuccess (Fetch.FetchSuccess "ok" _) = pure ()
assertFetchSuccess _ = assertFailure "expected FetchSuccess"

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module LowLevelTests where

import Control.Concurrent (
  MVar,
  newEmptyMVar,
  putMVar,
  readMVar,
  takeMVar,
  threadDelay,
  tryPutMVar,
 )
import Control.Concurrent.Async
import Control.Exception (
  AsyncException,
  ErrorCall (..),
  MaskingState (..),
  catch,
  finally,
  getMaskingState,
  try,
  uninterruptibleMask_,
 )
import Control.Monad
import Control.Monad.Managed
import Data.ByteString (
  ByteString,
  isPrefixOf,
  isSuffixOf,
 )
import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef)
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Set as S
import GHC.Conc (readTVarIO)
import GHC.Exts (fromList, toList)
import Network.GRPC.LowLevel
import Network.GRPC.LowLevel.Call (ClientCall (unsafeCC))
import qualified Network.GRPC.LowLevel.Call.Unregistered as U
import Network.GRPC.LowLevel.Client (Client (clientCQ))
import qualified Network.GRPC.LowLevel.Client.Unregistered as U
import Network.GRPC.LowLevel.CompletionQueue (
  createCompletionQueue,
  runCompletion,
  shutdownCompletionQueue,
  startCompletion,
 )
import Network.GRPC.LowLevel.GRPC (startGRPC, stopGRPC, threadDelaySecs)
import Network.GRPC.LowLevel.Op (runOps)
import Network.GRPC.LowLevel.Server (
  Server (outstandingForks, serverShuttingDown),
  forkServer,
 )
import qualified Network.GRPC.LowLevel.Server.Unregistered as U
import Network.GRPC.Unsafe (
  CallError (..),
  grpcCppVersionMajor,
  grpcCppVersionMinor,
  grpcIsInitialized,
 )
import System.Mem (performMajorGC)
import System.Mem.Weak (deRefWeak)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit as HU (
  Assertion,
  assertBool,
  assertEqual,
  assertFailure,
  testCase,
  (@?=),
 )

lowLevelTests :: TestTree
lowLevelTests =
  testGroup
    "Unit tests of low-level Haskell library"
    [ testGRPCBracket
    , testCompletionQueueCreateDestroy
    , testClientCreateDestroy
    , testClientCall
    , testClientTimeoutNoServer
    , testServerCreateDestroy
    , testMixRegisteredUnregistered
    , testPayload
    , testSSL
    , testAuthMetadataTransfer
    , testServerAuthProcessorCancel
    , testPayloadUnregistered
    , testServerCancel
    , testGoaway
    , testSlowServer
    , testServerCallExpirationCheck
    , testCustomUserAgent
    , testClientCompression
    , testClientServerCompression
    , testClientMaxReceiveMessageLengthChannelArg
    , testClientStreaming
    , testClientStreamingUnregistered
    , testServerStreaming
    , testServerStreamingUnregistered
    , testBiDiStreaming
    , testBiDiStreamingUnregistered
    , testIdleStreams
    , testStopServerWithPendingRequests
    , testDispatcherHoldsGRPC
    , testServerRequestInterruptible
    , testRecvInterruptible
    , testStartCompletionMasked
    , testRunCompletionMasked
    , testStopServerInterrupted
    , testForkServerDuringStop
    , testAuthCallbacksReleased
    , testBatchRepeatedOp
    , testBatchBuildFailure
    , testLongMetadata
    , testLargePayload
    , testMissingRequestMessage
    , testMissingRequestMessageServerStreaming
    , testMissingRequestMessageUnregistered
    , testMissingRequestMessageUnregisteredServerStreaming
    , testEmptyPayload
    ]

testGRPCBracket :: TestTree
testGRPCBracket =
  testCase "Start/stop GRPC" $ runManaged $ void mgdGRPC

testCompletionQueueCreateDestroy :: TestTree
testCompletionQueueCreateDestroy =
  testCase "Create/destroy CQ" $ runManaged $ do
    g <- mgdGRPC
    liftIO (withCompletionQueue g nop)

testClientCreateDestroy :: TestTree
testClientCreateDestroy =
  clientOnlyTest "start/stop" nop

testClientTimeoutNoServer :: TestTree
testClientTimeoutNoServer =
  clientOnlyTest "request timeout when server DNE" $ \c -> do
    rm <- clientRegisterMethodNormal c "/foo"
    r <- clientRequest c rm 1 "Hello" mempty
    r @?= Left GRPCIOTimeout

testServerCreateDestroy :: TestTree
testServerCreateDestroy =
  serverOnlyTest "start/stop" (["/foo"], [], [], []) nop

testMixRegisteredUnregistered :: TestTree
testMixRegisteredUnregistered =
  csTest
    "server uses unregistered calls to handle unknown endpoints"
    client
    server
    (["/foo"], [], [], [])
  where
    client c = do
      rm1 <- clientRegisterMethodNormal c "/foo"
      rm2 <- clientRegisterMethodNormal c "/bar"
      clientRequest c rm1 1 "Hello" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspBody @?= "reply test"
          initMD @?= dummyMeta
          trailMD @?= dummyMeta
      clientRequest c rm2 1 "bad endpoint" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspBody @?= ""
      return ()
    server s = do
      concurrently regThread unregThread
      return ()
      where
        regThread = do
          let rm = head (normalMethods s)
          _r <- serverHandleNormalCall s rm dummyMeta $ \c -> do
            payload c @?= "Hello"
            return ("reply test", dummyMeta, StatusOk, "")
          return ()
        unregThread = do
          U.serverHandleNormalCall s mempty $ \call _ -> do
            U.callMethod call @?= "/bar"
            return
              ( ""
              , mempty
              , StatusOk
              , StatusDetails "Wrong endpoint"
              )
          return ()

-- TODO: There seems to be a race here (and in other client/server pairs, of
-- course) about what gets reported when there is a failure. E.g., if one of the
-- Assertions fails in the request processing block for the server, we /may/ get
-- that error reported accurately as a call cancellation on the client, rather
-- than a useful error about the failure on the server. Maybe we'll need to
-- tweak EH behavior / async use.
testPayload :: TestTree
testPayload =
  csTest "registered normal request/response" client server (["/foo"], [], [], [])
  where
    clientMD =
      [ ("foo_key", "foo_val")
      , ("bar_key", "bar_val")
      , ("bar_key", "bar_repeated_val")
      ]
    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "Hello!" clientMD >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "reply test"
          details @?= okStatusDetails "details string"
          initMD @?= dummyMeta
          trailMD @?= dummyMeta
    server s = do
      let rm = head (normalMethods s)
      r <- serverHandleNormalCall s rm dummyMeta $ \c -> do
        payload c @?= "Hello!"
        checkMD "Server metadata mismatch" clientMD (metadata c)
        return ("reply test", dummyMeta, StatusOk, "details string")
      r @?= Right ()

testSSL :: TestTree
testSSL =
  csTest' "request/response using SSL" client server
  where
    clientConf =
      stdClientConf
        { clientSSLConfig =
            Just
              ( ClientSSLConfig
                  (Just "tests/ssl/localhost.crt")
                  Nothing
                  Nothing
              )
        }
    client = TestClient clientConf $ \c -> do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "hi" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "reply test"

    serverConf' =
      defServerConf
        { sslConfig =
            Just
              ( ServerSSLConfig
                  Nothing
                  "tests/ssl/localhost.key"
                  "tests/ssl/localhost.crt"
                  SslDontRequestClientCertificate
                  Nothing
              )
        }
    server = TestServer serverConf' $ \s -> do
      r <- U.serverHandleNormalCall s mempty $ \U.ServerCall{} body -> do
        body @?= "hi"
        return ("reply test", mempty, StatusOk, "")
      r @?= Right ()

-- NOTE: With auth plugin tests, if an auth plugin decides someone isn't
-- authenticated, then the call never happens from the perspective of
-- the server, so the server will continue to block waiting for a call. So, if
-- these tests hang forever, it's because auth failed and the server is still
-- waiting for a successfully authenticated call to come in.

testServerAuthProcessorCancel :: TestTree
testServerAuthProcessorCancel =
  csTest' "request rejection by auth processor" client server
  where
    clientConf =
      stdClientConf
        { clientSSLConfig =
            Just
              ( ClientSSLConfig
                  (Just "tests/ssl/localhost.crt")
                  Nothing
                  Nothing
              )
        }
    client = TestClient clientConf $ \c -> do
      rm <- clientRegisterMethodNormal c "/foo"
      r <- clientRequest c rm 10 "hi" mempty
      -- TODO: using checkReqRslt on this first result causes the test to hang!
      r @?= Left (GRPCIOBadStatusCode StatusUnauthenticated "denied!")
      clientRequest c rm 10 "hi" [("foo", "bar")] >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "reply test"

    serverProcessor = Just $ \_ m -> do
      let (status, details) =
            if M.member "foo" (unMap m)
              then (StatusOk, "")
              else (StatusUnauthenticated, "denied!")
      return $ AuthProcessorResult mempty mempty status details

    serverConf' =
      defServerConf
        { sslConfig =
            Just
              ( ServerSSLConfig
                  Nothing
                  "tests/ssl/localhost.key"
                  "tests/ssl/localhost.crt"
                  SslDontRequestClientCertificate
                  serverProcessor
              )
        }
    server = TestServer serverConf' $ \s -> do
      r <- U.serverHandleNormalCall s mempty $ \U.ServerCall{..} _body -> do
        checkMD
          "Handler only sees requests with good metadata"
          [("foo", "bar")]
          metadata
        return ("reply test", mempty, StatusOk, "")
      r @?= Right ()

testAuthMetadataTransfer :: TestTree
testAuthMetadataTransfer =
  csTest' "Auth metadata changes sent from client to server" client server
  where
    plugin :: ClientMetadataCreate
    plugin authMetaCtx = do
      let authCtx = (channelAuthContext authMetaCtx)

      addAuthProperty authCtx (AuthProperty "foo1" "bar1")
      newProps <- getAuthProperties authCtx
      let addedProp = find ((== "foo1") . authPropName) newProps
      addedProp @?= Just (AuthProperty "foo1" "bar1")
      return $ ClientMetadataCreateResult authMD StatusOk ""
    authMD :: MetadataMap
    authMD =
      [ ("foo", "bar")
      , ("x-auth-metadata-over-23-bytes", B.replicate 64 120)
      ]
    clientConf =
      stdClientConf
        { clientSSLConfig =
            Just
              ( ClientSSLConfig
                  (Just "tests/ssl/localhost.crt")
                  Nothing
                  (Just plugin)
              )
        }
    client = TestClient clientConf $ \c -> do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "hi" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "reply test"

    serverProcessor :: Maybe ProcessMeta
    serverProcessor = Just $ \authCtx m -> do
      let expected = authMD

      props <- getAuthProperties authCtx
      let clientProp = find ((== "foo1") . authPropName) props
      assertBool
        "server plugin doesn't see auth properties set by client"
        (clientProp == Nothing)
      checkMD "server plugin sees metadata added by client plugin" expected m
      return $ AuthProcessorResult mempty mempty StatusOk ""

    serverConf' =
      defServerConf
        { sslConfig =
            Just
              ( ServerSSLConfig
                  Nothing
                  "tests/ssl/localhost.key"
                  "tests/ssl/localhost.crt"
                  SslDontRequestClientCertificate
                  serverProcessor
              )
        }
    server = TestServer serverConf' $ \s -> do
      r <- U.serverHandleNormalCall s mempty $ \U.ServerCall{} body -> do
        body @?= "hi"
        return ("reply test", mempty, StatusOk, "")
      r @?= Right ()

testServerCancel :: TestTree
testServerCancel =
  csTest "server cancel call" client server (["/foo"], [], [], [])
  where
    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "" mempty >>= \case
        Left (GRPCIOBadStatusCode s _) -> s @?= StatusCancelled
        r -> assertFailure ("expected a cancellation, got: " ++ show r)
    server s = do
      let rm = head (normalMethods s)
      r <- serverHandleNormalCall s rm mempty $ \c -> do
        serverCallCancel c StatusCancelled ""
        return (mempty, mempty, StatusCancelled, "")
      r @?= Right ()

testServerStreaming :: TestTree
testServerStreaming =
  csTest "server streaming" client server ([], [], ["/feed"], [])
  where
    clientInitMD = [("client", "initmd")]
    serverInitMD = [("server", "initmd")]
    clientPay = "FEED ME!"
    pays = ["ONE", "TWO", "THREE", "FOUR"] :: [ByteString]

    client c = do
      rm <- clientRegisterMethodServerStreaming c "/feed"
      eea <- clientReader c rm 10 clientPay clientInitMD $ \_cc initMD recv -> do
        checkMD "Server initial metadata mismatch" serverInitMD initMD
        forM_ pays $ \p -> recv `is` Right (Just p)
        recv `is` Right Nothing
      eea @?= Right (dummyMeta, StatusOk, okStatusDetails "dtls")

    server s = do
      let rm = head (sstreamingMethods s)
      r <- serverWriter s rm serverInitMD $ \sc send -> do
        checkMD "Server request metadata mismatch" clientInitMD (metadata sc)
        payload sc @?= clientPay
        forM_ pays $ \p -> send p `is` Right ()
        return (dummyMeta, StatusOk, "dtls")
      r @?= Right ()

-- TODO: these unregistered streaming tests are basically the same as the
-- registered ones. Reduce duplication.
-- TODO: Once client-side unregistered streaming functions are added, switch
-- to using them in these tests.
testServerStreamingUnregistered :: TestTree
testServerStreamingUnregistered =
  csTest "unregistered server streaming" client server ([], [], [], [])
  where
    clientInitMD = [("client", "initmd")]
    serverInitMD = [("server", "initmd")]
    clientPay = "FEED ME!"
    pays = ["ONE", "TWO", "THREE", "FOUR"] :: [ByteString]

    client c = do
      rm <- clientRegisterMethodServerStreaming c "/feed"
      eea <- clientReader c rm 10 clientPay clientInitMD $ \_cc initMD recv -> do
        checkMD "Server initial metadata mismatch" serverInitMD initMD
        forM_ pays $ \p -> recv `is` Right (Just p)
        recv `is` Right Nothing
      eea @?= Right (dummyMeta, StatusOk, okStatusDetails "dtls")

    server s = U.withServerCallAsync s $ \call -> do
      r <- U.serverWriter s call serverInitMD $ \sc send -> do
        checkMD "Server request metadata mismatch" clientInitMD (metadata sc)
        payload sc @?= clientPay
        forM_ pays $ \p -> send p `is` Right ()
        return (dummyMeta, StatusOk, "dtls")
      r @?= Right ()

testClientStreaming :: TestTree
testClientStreaming =
  csTest "client streaming" client server ([], ["/slurp"], [], [])
  where
    clientInitMD = [("a", "b")]
    serverInitMD = [("x", "y")]
    trailMD = dummyMeta
    serverRsp = "serverReader reply"
    serverDtls = "deets"
    serverStatus = StatusOk
    pays = ["P_ONE", "P_TWO", "P_THREE"] :: [ByteString]

    client c = do
      rm <- clientRegisterMethodClientStreaming c "/slurp"
      eea <- clientWriter c rm 10 clientInitMD $ \send -> do
        -- liftIO $ checkMD "Server initial metadata mismatch" serverInitMD initMD
        forM_ pays $ \p -> send p `is` Right ()
      eea @?= Right (Just serverRsp, serverInitMD, trailMD, serverStatus, okStatusDetails serverDtls)

    server s = do
      let rm = head (cstreamingMethods s)
      eea <- serverReader s rm serverInitMD $ \sc recv -> do
        checkMD "Client request metadata mismatch" clientInitMD (metadata sc)
        forM_ pays $ \p -> recv `is` Right (Just p)
        recv `is` Right Nothing
        return (Just serverRsp, trailMD, serverStatus, serverDtls)
      eea @?= Right ()

testClientStreamingUnregistered :: TestTree
testClientStreamingUnregistered =
  csTest "unregistered client streaming" client server ([], [], [], [])
  where
    clientInitMD = [("a", "b")]
    serverInitMD = [("x", "y")]
    trailMD = dummyMeta
    serverRsp = "serverReader reply"
    serverDtls = "deets"
    serverStatus = StatusOk
    pays = ["P_ONE", "P_TWO", "P_THREE"] :: [ByteString]

    client c = do
      rm <- clientRegisterMethodClientStreaming c "/slurp"
      eea <- clientWriter c rm 10 clientInitMD $ \send -> do
        -- liftIO $ checkMD "Server initial metadata mismatch" serverInitMD initMD
        forM_ pays $ \p -> send p `is` Right ()
      eea @?= Right (Just serverRsp, serverInitMD, trailMD, serverStatus, okStatusDetails serverDtls)

    server s = U.withServerCallAsync s $ \call -> do
      eea <- U.serverReader s call serverInitMD $ \sc recv -> do
        checkMD "Client request metadata mismatch" clientInitMD (metadata sc)
        forM_ pays $ \p -> recv `is` Right (Just p)
        recv `is` Right Nothing
        return (Just serverRsp, trailMD, serverStatus, serverDtls)
      eea @?= Right ()

testBiDiStreaming :: TestTree
testBiDiStreaming =
  csTest "bidirectional streaming" client server ([], [], [], ["/bidi"])
  where
    clientInitMD = [("bidi-streaming", "client")]
    serverInitMD = [("bidi-streaming", "server")]
    trailMD = dummyMeta
    serverStatus = StatusOk
    serverDtls = "deets"

    client c = do
      rm <- clientRegisterMethodBiDiStreaming c "/bidi"
      eea <- clientRW c rm 10 clientInitMD $ \_cc getMD recv send writesDone -> do
        either clientFail (checkMD "Server rsp metadata mismatch" serverInitMD) =<< getMD
        send "cw0" `is` Right ()
        recv `is` Right (Just "sw0")
        send "cw1" `is` Right ()
        recv `is` Right (Just "sw1")
        recv `is` Right (Just "sw2")
        writesDone `is` Right ()
        recv `is` Right Nothing
      eea @?= Right (trailMD, serverStatus, okStatusDetails serverDtls)

    server s = do
      let rm = head (bidiStreamingMethods s)
      eea <- serverRW s rm serverInitMD $ \sc recv send -> do
        checkMD "Client request metadata mismatch" clientInitMD (metadata sc)
        recv `is` Right (Just "cw0")
        send "sw0" `is` Right ()
        recv `is` Right (Just "cw1")
        send "sw1" `is` Right ()
        send "sw2" `is` Right ()
        recv `is` Right Nothing
        return (trailMD, serverStatus, serverDtls)
      eea @?= Right ()

testBiDiStreamingUnregistered :: TestTree
testBiDiStreamingUnregistered =
  csTest "unregistered bidirectional streaming" client server ([], [], [], [])
  where
    clientInitMD = [("bidi-streaming", "client")]
    serverInitMD = [("bidi-streaming", "server")]
    trailMD = dummyMeta
    serverStatus = StatusOk
    serverDtls = "deets"

    client c = do
      rm <- clientRegisterMethodBiDiStreaming c "/bidi"
      eea <- clientRW c rm 10 clientInitMD $ \_cc getMD recv send writesDone -> do
        either clientFail (checkMD "Server rsp metadata mismatch" serverInitMD) =<< getMD
        send "cw0" `is` Right ()
        recv `is` Right (Just "sw0")
        send "cw1" `is` Right ()
        recv `is` Right (Just "sw1")
        recv `is` Right (Just "sw2")
        writesDone `is` Right ()
        recv `is` Right Nothing
      eea @?= Right (trailMD, serverStatus, okStatusDetails serverDtls)

    server s = U.withServerCallAsync s $ \call -> do
      eea <- U.serverRW s call serverInitMD $ \sc recv send -> do
        checkMD "Client request metadata mismatch" clientInitMD (metadata sc)
        recv `is` Right (Just "cw0")
        send "sw0" `is` Right ()
        recv `is` Right (Just "cw1")
        send "sw1" `is` Right ()
        send "sw2" `is` Right ()
        recv `is` Right Nothing
        return (trailMD, serverStatus, serverDtls)
      eea @?= Right ()

--------------------------------------------------------------------------------
-- Unregistered tests

testClientCall :: TestTree
testClientCall =
  clientOnlyTest "create/destroy call" $ \c -> do
    r <- U.withClientCall c "/foo" 10 $ const $ return $ Right ()
    r @?= Right ()

testPayloadUnregistered :: TestTree
testPayloadUnregistered =
  csTest "unregistered normal request/response" client server ([], [], [], [])
  where
    client c =
      U.clientRequest c "/foo" 10 "Hello!" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "reply test"
          details @?= okStatusDetails "details string"
    server s = do
      r <- U.serverHandleNormalCall s mempty $ \U.ServerCall{..} body -> do
        body @?= "Hello!"
        callMethod @?= "/foo"
        return ("reply test", mempty, StatusOk, "details string")
      r @?= Right ()

testGoaway :: TestTree
testGoaway =
  csTest
    "Client handles server shutdown gracefully"
    client
    server
    (["/foo"], [], [], [])
  where
    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "" mempty
      clientRequest c rm 10 "" mempty
      eer <- clientRequest c rm 1 "" mempty
      assertBool ("Client handles server shutdown gracefully, got: " ++ show eer) $ case eer of
        Left (GRPCIOBadStatusCode StatusUnavailable _) -> True
        Left (GRPCIOBadStatusCode StatusCancelled _) -> True
        Left (GRPCIOBadStatusCode StatusDeadlineExceeded "Deadline Exceeded") -> True
        Left GRPCIOTimeout -> True
        Left GRPCIOShutdown -> True
        _ -> False

    server s = do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty dummyHandler
      serverHandleNormalCall s rm mempty dummyHandler
      return ()

testSlowServer :: TestTree
testSlowServer =
  csTest "Client handles slow server response" client server (["/foo"], [], [], [])
  where
    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      result <- clientRequest c rm 1 "" mempty
      result @?= Left (GRPCIOBadStatusCode StatusDeadlineExceeded "Deadline Exceeded")
    server s = do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty $ \_ -> do
        threadDelay (2 * 10 ^ (6 :: Int))
        return dummyResp
      return ()

testServerCallExpirationCheck :: TestTree
testServerCallExpirationCheck =
  csTest "Check for call expiration" client server (["/foo"], [], [], [])
  where
    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      void $ clientRequest c rm 3 "" mempty
    server s = do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty $ \c -> do
        exp1 <- serverCallIsExpired c
        assertBool "Call isn't expired when handler starts" $ not exp1
        threadDelaySecs 1
        exp2 <- serverCallIsExpired c
        assertBool "Call isn't expired after 1 second" $ not exp2
        threadDelaySecs 3
        exp3 <- serverCallIsExpired c
        assertBool "Call is expired after 4 seconds" exp3
        return dummyResp
      return ()

testCustomUserAgent :: TestTree
testCustomUserAgent =
  csTest' "Server sees custom user agent prefix/suffix" client server
  where
    clientArgs = [UserAgentPrefix "prefix!", UserAgentSuffix "suffix!"]
    client =
      TestClient (ClientConfig "localhost:50051" clientArgs Nothing Nothing) $
        \c -> do
          rm <- clientRegisterMethodNormal c "/foo"
          void $ clientRequest c rm 4 "" mempty
    server = TestServer (serverConf (["/foo"], [], [], [])) $ \s -> do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty $ \c -> do
        ua <- case M.findWithDefault [] "user-agent" (unMap (metadata c)) of
          [] -> fail "user-agent missing from metadata."
          [ua] -> return ua
          _ -> fail "multiple user-agent keys."
        assertBool "User agent prefix is present" $ isPrefixOf "prefix!" ua
        assertBool "User agent suffix is present" $ isSuffixOf "suffix!" ua
        return dummyResp
      return ()

testClientCompression :: TestTree
testClientCompression =
  csTest' "client-only compression: no errors" client server
  where
    client =
      TestClient
        ( ClientConfig
            "localhost:50051"
            [CompressionAlgArg GrpcCompressDeflate]
            Nothing
            Nothing
        )
        $ \c -> do
          rm <- clientRegisterMethodNormal c "/foo"
          void $ clientRequest c rm 1 "hello" mempty
    server = TestServer (serverConf (["/foo"], [], [], [])) $ \s -> do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty $ \c -> do
        payload c @?= "hello"
        return dummyResp
      return ()

testClientServerCompression :: TestTree
testClientServerCompression =
  csTest' "client/server compression: no errors" client server
  where
    cconf =
      ClientConfig
        "localhost:50051"
        [CompressionAlgArg GrpcCompressDeflate]
        Nothing
        Nothing
    client = TestClient cconf $ \c -> do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 1 "hello" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= "hello"
          details @?= ""
          initMD @?= dummyMeta
          trailMD @?= dummyMeta
      return ()
    sconf =
      ServerConfig
        "localhost"
        50051
        ["/foo"]
        []
        []
        []
        [CompressionAlgArg GrpcCompressDeflate]
        Nothing
    server = TestServer sconf $ \s -> do
      let rm = head (normalMethods s)
      serverHandleNormalCall s rm dummyMeta $ \sc -> do
        payload sc @?= "hello"
        return ("hello", dummyMeta, StatusOk, StatusDetails "")
      return ()

testClientMaxReceiveMessageLengthChannelArg :: TestTree
testClientMaxReceiveMessageLengthChannelArg = do
  testGroup
    "max receive message length channel arg (client channel)"
    [ csTest' "payload size < small bound succeeds" (shouldSucceed 4) server
    , csTest' "payload size > small bound fails" shouldFail server
    , csTest' "payload size < bound too large for a C int succeeds" (shouldSucceed (2 ^ (40 :: Int))) server
    ]
  where
    -- The server always sends a 4-byte payload
    pay = "four"
    server = TestServer (ServerConfig "localhost" 50051 ["/foo"] [] [] [] [] Nothing) $ \s -> do
      let rm = head (normalMethods s)
      void $ serverHandleNormalCall s rm mempty $ \sc -> do
        payload sc @?= pay
        pure (pay, mempty, StatusOk, StatusDetails "")

    clientMax n k = TestClient conf $ \c -> do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 1 pay mempty >>= k
      where
        conf = ClientConfig "localhost:50051" [MaxReceiveMessageLength n] Nothing Nothing

    -- Expect success when the max recv payload size is at least 4 bytes, and
    -- we are sent 4.
    shouldSucceed n = clientMax n $ checkReqRslt $ \NormalRequestResult{..} -> do
      rspCode @?= StatusOk
      rspBody @?= pay
      details @?= ""

    -- Expect failure when the max recv payload size is set to 3 bytes, and we
    -- are sent 4.
    shouldFail = clientMax 3 $ \case
      Left (GRPCIOBadStatusCode StatusResourceExhausted _) ->
        pure ()
      rsp ->
        clientFail ("Expected failure response, but got: " ++ show rsp)

--------------------------------------------------------------------------------
-- Completion queue tests

-- | Idle streams must not stall other calls: any number of operations can be
-- blocked on a completion queue at once.
--
-- @nIdle@ bidirectional streams are opened and left idle, with both ends of
-- each blocked in 'recv'. An unrelated unary call must still be answered.
testIdleStreams :: TestTree
testIdleStreams =
  testCase ("Client/Server - unary call succeeds with " ++ show nIdle ++ " idle streams") $ do
    -- One put per stream whose server end is about to block in recv.
    parked <- newEmptyMVar
    -- Filled to let the idle streams finish.
    release <- newEmptyMVar
    runClientServer
      (stdTestClient (client parked release))
      (TestServer defServerConf (server parked))
  where
    nIdle = 24 :: Int

    server parked s =
      replicateM_ (nIdle + 1) $ U.withServerCallAsync s $ \call ->
        if U.callMethod call == "/idle"
          then void $ U.serverRW s call mempty $ \_sc recv _send -> do
            putMVar parked ()
            -- Blocks until the client half-closes.
            void recv
            pure (mempty, StatusOk, "")
          else void $ U.serverHandleNormalCall' call mempty $ \_ _ ->
            pure ("pong", mempty, StatusOk, "")

    client parked release c = do
      rmIdle <- clientRegisterMethodBiDiStreaming c "/idle"
      rmPing <- clientRegisterMethodNormal c "/ping"
      streams <- replicateM nIdle $ async $
        clientRW c rmIdle 30 mempty $ \_cc _getMD recv _send writesDone ->
          -- Blocks until the server finishes the call.
          withAsync recv $ \blocked -> do
            readMVar release
            void writesDone
            void (wait blocked)
      replicateM_ nIdle (takeMVar parked)
      -- Let the streams enter recv.
      threadDelay 200000
      -- Always unblock the streams, so a stalled ping still shuts down cleanly.
      r <-
        clientRequest c rmPing 5 "ping" mempty
          `finally` putMVar release ()
      mapM_ wait streams
      fmap rspBody r @?= Right "pong"

testStopServerWithPendingRequests :: TestTree
testStopServerWithPendingRequests =
  testCase ("Server - stops with " ++ show nPending ++ " pending requests") $ do
    r <-
      timeout (20 * 10 ^ (6 :: Int)) $
        withGRPC $ \g -> do
          pending <- withServer g defServerConf $ \s -> do
            -- No client ever connects, so every request stays pending.
            requests <-
              replicateM nPending $
                async (U.withServerCall s (\_ -> pure (Right ())))
            -- Let the requests reach gRPC before the server is stopped.
            threadDelay 500000
            pure requests
          -- The requests fail once the server shuts down.
          mapM wait pending
    fmap (all isLeft) r @?= Just True
  where
    nPending = 100 :: Int

-- | Each queue's dispatcher holds its own gRPC reference until it has destroyed
-- the queue, so gRPC cannot be torn down while the dispatcher can still call
-- into it (e.g. after 'shutdownCompletionQueue' times out and the user calls
-- 'stopGRPC' anyway).
--
-- Relies on the suite running sequentially, so that no other test holds a gRPC
-- reference at the same time.
testDispatcherHoldsGRPC :: TestTree
testDispatcherHoldsGRPC =
  testCase "CompletionQueue - dispatcher keeps gRPC initialized until the queue is destroyed" $ do
    before <- grpcIsInitialized
    assertBool "gRPC was already initialized before the test" (not before)
    g <- startGRPC
    cq <- createCompletionQueue g
    stopGRPC g
    afterStop <- grpcIsInitialized
    shutdownRes <- shutdownCompletionQueue cq
    afterShutdown <- grpcIsInitialized
    assertBool "gRPC was shut down while the dispatcher was still running" afterStop
    shutdownRes @?= Right ()
    assertBool "dispatcher did not release its gRPC reference" (not afterShutdown)

testServerRequestInterruptible :: TestTree
testServerRequestInterruptible =
  testCase "Client/Server - interrupted request cancels the next call" $ do
    abandoned <- newEmptyMVar
    runClientServer
      (stdTestClient (client abandoned))
      (TestServer defServerConf (server abandoned))
  where
    server abandoned s = do
      r <- timeout 1000000 (U.withServerCall s (\_ -> pure (Right ())))
      r @?= Nothing
      putMVar abandoned ()
      void $ U.serverHandleNormalCall s mempty $ \_ _ ->
        pure ("pong", mempty, StatusOk, "")

    client abandoned c = do
      takeMVar abandoned
      first <- U.clientRequest c "/ping" 5 "" mempty
      second <- U.clientRequest c "/ping" 5 "" mempty
      case first of
        Left (GRPCIOBadStatusCode StatusCancelled _) -> pure ()
        _ -> assertFailure ("expected the first call to be cancelled, got: " ++ show first)
      fmap rspBody second @?= Right "pong"

-- | A thread blocked in 'recv' can be cancelled, and the batch it abandons
-- still completes.
--
-- If the batch never completed, the client queue's dispatcher would not exit
-- and would keep its gRPC reference, so gRPC would still be initialized at the
-- end. Relies on the suite running sequentially.
testRecvInterruptible :: TestTree
testRecvInterruptible =
  testCase "Client/Server - thread blocked in recv can be cancelled" $ do
    parked <- newEmptyMVar
    release <- newEmptyMVar
    runClientServer
      (stdTestClient (client parked release))
      (TestServer defServerConf (server release))
    initialized <- grpcIsInitialized
    assertBool "the abandoned batch kept gRPC initialized" (not initialized)
  where
    server release s = do
      U.withServerCallAsync s $ \call ->
        void $ U.serverRW s call mempty $ \_sc _recv _send -> do
          readMVar release
          pure (mempty, StatusOk, "")
      readMVar release

    client parked release c = do
      rm <- clientRegisterMethodBiDiStreaming c "/idle"
      stream <- async $
        clientRW c rm 30 mempty $ \_cc _getMD recv _send _writesDone -> do
          putMVar parked ()
          void recv
      takeMVar parked
      -- Let the stream enter recv.
      threadDelay 200000
      r <-
        timeout 5000000 (cancel stream)
          `finally` putMVar release ()
      r @?= Just ()

testStartCompletionMasked :: TestTree
testStartCompletionMasked =
  testCase "CompletionQueue - operations start with asynchronous exceptions masked" $
    withGRPC $ \g -> withCompletionQueue g $ \cq -> do
      st <- newEmptyMVar
      void $ startCompletion cq $ \_ ->
        Left GRPCIOTimeout <$ (getMaskingState >>= putMVar st)
      takeMVar st >>= (@?= MaskedInterruptible)

testRunCompletionMasked :: TestTree
testRunCompletionMasked =
  testCase "CompletionQueue - buffers are acquired and freed with asynchronous exceptions masked" $
    withGRPC $ \g -> withCompletionQueue g $ \cq -> do
      acquired <- newEmptyMVar
      released <- newEmptyMVar
      res <-
        runCompletion
          cq
          (getMaskingState >>= putMVar acquired)
          (\() -> getMaskingState >>= putMVar released)
          (\() _ -> pure ())
          (\() _ -> pure (Left GRPCIOTimeout))
          pure
      res @?= Left GRPCIOTimeout
      takeMVar acquired >>= (@?= MaskedInterruptible)
      takeMVar released >>= (@?= MaskedInterruptible)

-- | Cancel a thread blocked in 'stopServer', and check that the server is
-- still torn down.
--
-- A server or queue left behind keeps a dispatcher alive holding a gRPC
-- reference, so gRPC would still be initialized at the end. Relies on the
-- suite running sequentially.
interruptedStopServer ::
  -- | Run with the server; 'stopServer' must block once this returns.
  (Server -> IO ()) ->
  -- | Check that 'stopServer' is blocked where the test intends.
  (Server -> Assertion) ->
  -- | Unblock 'stopServer'. Must be safe to run more than once.
  IO () ->
  Assertion
interruptedStopServer body blockedAt release = do
  started <- newEmptyMVar
  server <- async $ withGRPC $ \g -> withServer g defServerConf $ \s -> do
    body s
    putMVar started s
  cancelled <- interrupt server started `finally` release
  cancelled @?= Just ()
  stopped <- timeout 10000000 (waitUntil (not <$> grpcIsInitialized))
  assertBool "the interrupted stopServer left gRPC initialized" (stopped == Just ())
  where
    interrupt :: Async () -> MVar Server -> IO (Maybe ())
    interrupt server started = do
      s <-
        race (waitCatch server) (takeMVar started)
          >>= either (assertFailure . ("server exited early: " ++) . show) pure
      -- Let stopServer reach the point it blocks at.
      threadDelay 200000
      blockedAt s
      withAsync (cancel server) $ \cancelling -> do
        -- Let the exception reach stopServer.
        threadDelay 200000
        release
        timeout 10000000 (wait cancelling)

testStopServerInterrupted :: TestTree
testStopServerInterrupted =
  testGroup
    "Server - interrupted stopServer still tears down"
    [ testCase "while waiting for an in-flight call" inFlightCall
    , testCase "while killing a masked handler" maskedHandler
    , testCase "while waiting for a killed handler to exit" lingeringHandler
    ]
  where
    inFlightCall :: Assertion
    inFlightCall = do
      gate <- newEmptyMVar
      arrived <- newEmptyMVar
      withAsync client $ \_ ->
        interruptedStopServer (serveOne gate arrived) inShutdownNotify (open gate)

    maskedHandler :: Assertion
    maskedHandler = do
      gate <- newEmptyMVar
      interruptedStopServer (parkFork (masked gate)) inCleanupForks (open gate)

    lingeringHandler :: Assertion
    lingeringHandler = do
      gate <- newEmptyMVar
      interruptedStopServer (parkFork (lingering gate)) inCleanupForks (open gate)

    client :: IO ()
    client = threadDelay 100000 >> runTestClient (stdTestClient ping)

    ping :: Client -> IO ()
    ping c = void (U.clientRequest c "/ping" 20 "" mempty)

    -- Answers one call once the gate opens, and returns when it has arrived.
    serveOne :: MVar () -> MVar () -> Server -> IO ()
    serveOne gate arrived s = do
      void $ async $ U.serverHandleNormalCall s mempty $ \_ _ -> do
        putMVar arrived ()
        readMVar gate
        pure ("pong", mempty, StatusOk, "")
      takeMVar arrived

    -- Cannot receive the kill until the gate opens, so 'killThread' blocks.
    masked :: MVar () -> MVar () -> IO ()
    masked gate parked =
      uninterruptibleMask_ (putMVar parked () >> readMVar gate)

    -- Receives the kill but exits only once the gate opens.
    lingering :: MVar () -> MVar () -> IO ()
    lingering gate parked =
      (putMVar parked () >> threadDelaySecs 60)
        `catch` \(_ :: AsyncException) -> readMVar gate

    -- Forks the handler from the server, and returns once it is running.
    parkFork :: (MVar () -> IO ()) -> Server -> IO ()
    parkFork handler s = do
      parked <- newEmptyMVar
      void (forkServer s (handler parked))
      takeMVar parked

    inShutdownNotify :: Server -> Assertion
    inShutdownNotify s = readTVarIO (serverShuttingDown s) >>= (@?= False)

    inCleanupForks :: Server -> Assertion
    inCleanupForks s = do
      readTVarIO (serverShuttingDown s) >>= (@?= True)
      (S.size <$> readTVarIO (outstandingForks s)) >>= (@?= 1)

    open :: MVar () -> IO ()
    open gate = void (tryPutMVar gate ())

-- | A handler forked while the server is stopping is either killed or never
-- run, so 'stopServer' does not wait on it.
--
-- Several threads fork handlers that block until the gate opens, while the
-- server is stopped. The gate stays shut until the end, so a handler that
-- escapes the kill hangs 'stopServer'.
testForkServerDuringStop :: TestTree
testForkServerDuringStop =
  testCase "Server - stops while handlers are being forked" $ do
    gate <- newEmptyMVar
    stopped <-
      timeout 20000000 (replicateM_ 20 (attempt gate))
        `finally` putMVar gate ()
    stopped @?= Just ()
  where
    attempt :: MVar () -> IO ()
    attempt gate = withGRPC $ \g -> do
      forkers <- withServer g defServerConf $ \s -> do
        forkers <- replicateM 4 (async (forkLoop s gate))
        threadDelay 5000
        pure forkers
      mapM_ wait forkers

    forkLoop :: Server -> MVar () -> IO ()
    forkLoop s gate = do
      forked <- forkServer s (readMVar gate)
      when forked (forkLoop s gate)

testAuthCallbacksReleased :: TestTree
testAuthCallbacksReleased =
  testGroup
    "Auth callbacks are released"
    [ testCase "Client - metadata plugin" (released clientPlugin)
    , testCase "Server - metadata processor" (released serverProcessor)
    ]
  where
    released :: (GRPC -> IORef () -> IO ()) -> Assertion
    released use = do
      weak <- withGRPC $ \g -> do
        ref <- newIORef ()
        weak <- mkWeakIORef ref (pure ())
        use g ref
        pure weak
      dead <- timeout 10000000 (waitUntil (performMajorGC >> isNothing <$> deRefWeak weak))
      assertBool "the callback is still alive" (dead == Just ())

    clientPlugin :: GRPC -> IORef () -> IO ()
    clientPlugin g ref = withClient g conf nop
      where
        plugin _ = ClientMetadataCreateResult mempty StatusOk "" <$ readIORef ref
        conf =
          stdClientConf
            { clientSSLConfig =
                Just (ClientSSLConfig (Just "tests/ssl/localhost.crt") Nothing (Just plugin))
            }

    serverProcessor :: GRPC -> IORef () -> IO ()
    serverProcessor g ref = withServer g conf nop
      where
        processor _ _ = AuthProcessorResult mempty mempty StatusOk "" <$ readIORef ref
        conf =
          defServerConf
            { sslConfig =
                Just
                  ( ServerSSLConfig
                      Nothing
                      "tests/ssl/localhost.key"
                      "tests/ssl/localhost.crt"
                      SslDontRequestClientCertificate
                      (Just processor)
                  )
            }

testBatchRepeatedOp :: TestTree
testBatchRepeatedOp =
  clientOnlyTest "batch with a repeated op is rejected" $ \c -> do
    r <- U.withClientCall c "/foo" 10 $ \cc ->
      Right . void
        <$> runOps
          (unsafeCC cc)
          (clientCQ c)
          [OpSendCloseFromClient, OpSendCloseFromClient]
    r @?= Right (Left (GRPCIOCallError CallErrorTooManyOperations))

testBatchBuildFailure :: TestTree
testBatchBuildFailure =
  clientOnlyTest "batch that fails to build rethrows" $ \c -> do
    r <- try $ U.withClientCall c "/foo" 10 $ \cc ->
      void
        <$> runOps
          (unsafeCC cc)
          (clientCQ c)
          [ OpSendInitialMetadata [("key", B.replicate 64 120)]
          , OpSendMessage (error "boom")
          ]
    case r of
      Left (ErrorCall "boom") -> pure ()
      _ -> assertFailure ("expected the build failure to be rethrown, got: " ++ show r)

testLongMetadata :: TestTree
testLongMetadata =
  csTest "heap-sized metadata round trip" client server (["/foo"], [], [], [])
  where
    rounds = 200

    longMD :: ByteString -> MetadataMap
    longMD key = [(key, B.replicate 64 120)]

    clientMD = longMD "x-client-metadata-over-23-bytes"
    serverMD = longMD "x-server-metadata-over-23-bytes"

    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      replicateM_ rounds $
        clientRequest c rm 10 "Hello!" clientMD >>= do
          checkReqRslt $ \NormalRequestResult{..} -> do
            rspCode @?= StatusOk
            checkMD "initial metadata mismatch" serverMD initMD
            checkMD "trailing metadata mismatch" serverMD trailMD

    server s = do
      let rm = head (normalMethods s)
      replicateM_ rounds $ do
        r <- serverHandleNormalCall s rm serverMD $ \c -> do
          checkMD "request metadata mismatch" clientMD (metadata c)
          return ("reply test", serverMD, StatusOk, "")
        r @?= Right ()

testLargePayload :: TestTree
testLargePayload =
  csTest "large request/response" client server (["/foo"], [], [], [])
  where
    request = B.pack (take (1024 * 1024) (cycle [0 .. 250]))
    response = B.reverse request

    client c = do
      rm <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 request mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          assertBool "response body mismatch" (rspBody == response)

    server s = do
      let rm = head (normalMethods s)
      r <- serverHandleNormalCall s rm mempty $ \c -> do
        assertBool "request body mismatch" (payload c == request)
        return (response, mempty, StatusOk, "")
      r @?= Right ()

testEmptyPayload :: TestTree
testEmptyPayload =
  csTest "empty request body" client server (["/foo"], [], [], [])
  where
    client :: Client -> IO ()
    client c = do
      rm :: RegisteredMethod 'Normal <- clientRegisterMethodNormal c "/foo"
      clientRequest c rm 10 "" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> do
          rspCode @?= StatusOk
          rspBody @?= ""

    server :: Server -> IO ()
    server s = do
      let rm :: RegisteredMethod 'Normal
          rm = head (normalMethods s)
      r :: Either GRPCIOError () <-
        serverHandleNormalCall s rm mempty $ \(c :: ServerCall ByteString) -> do
          payload c @?= ""
          return ("", mempty, StatusOk, "")
      r @?= Right ()

testMissingRequestMessage :: TestTree
testMissingRequestMessage =
  csTest "request without a message is rejected with INTERNAL" client server (["/foo"], [], [], [])
  where
    client :: Client -> IO ()
    client c = do
      rm :: RegisteredMethod 'Normal <- clientRegisterMethodNormal c "/foo"
      code :: StatusCode <- sendNoMessage c rm
      code @?= StatusInternal
      clientRequest c rm 10 "Hello!" mempty >>= do
        checkReqRslt $ \NormalRequestResult{..} -> rspCode @?= StatusOk

    server :: Server -> IO ()
    server s = do
      let rm :: RegisteredMethod 'Normal
          rm = head (normalMethods s)
      serverHandleNormalCall s rm mempty dummyHandler >>= \case
        Left (GRPCIOBadStatusCode StatusInternal _) -> pure ()
        (r :: Either GRPCIOError ()) -> assertFailure ("expected an INTERNAL rejection, got: " ++ show r)
      r :: Either GRPCIOError () <-
        serverHandleNormalCall s rm mempty $ \(c :: ServerCall ByteString) -> do
          payload c @?= "Hello!"
          return ("reply", mempty, StatusOk, "")
      r @?= Right ()

testMissingRequestMessageServerStreaming :: TestTree
testMissingRequestMessageServerStreaming =
  csTest "server streaming request without a message is rejected with INTERNAL" client server ([], [], ["/feed"], [])
  where
    client :: Client -> IO ()
    client c = do
      rm :: RegisteredMethod 'ServerStreaming <- clientRegisterMethodServerStreaming c "/feed"
      code :: StatusCode <- sendNoMessage c rm
      code @?= StatusInternal

    server :: Server -> IO ()
    server s = do
      r :: Either GRPCIOError () <-
        serverWriter s (head (sstreamingMethods s)) mempty $
          \(_ :: ServerCall ByteString) (_ :: StreamSend ByteString) -> pure (mempty, StatusOk, "")
      case r of
        Left (GRPCIOBadStatusCode StatusInternal _) -> pure ()
        _ -> assertFailure ("expected an INTERNAL rejection, got: " ++ show r)

testMissingRequestMessageUnregistered :: TestTree
testMissingRequestMessageUnregistered =
  csTest "unregistered request without a message is rejected with INTERNAL" client server ([], [], [], [])
  where
    client :: Client -> IO ()
    client c = do
      code <- U.withClientCall c "/foo" 10 (noMessageCall c) >>= statusOf
      code @?= StatusInternal
      U.clientRequest c "/foo" 10 "Hello!" mempty >>= checkReqRslt (\NormalRequestResult{..} -> rspCode @?= StatusOk)

    server :: Server -> IO ()
    server s = do
      U.serverHandleNormalCall s mempty (\_ _ -> pure dummyResp) >>= \case
        Left (GRPCIOBadStatusCode StatusInternal _) -> pure ()
        r -> assertFailure ("expected an INTERNAL rejection, got: " ++ show r)
      r <- U.serverHandleNormalCall s mempty $ \_ body -> do
        body @?= "Hello!"
        pure ("reply", mempty, StatusOk, "")
      r @?= Right ()

testMissingRequestMessageUnregisteredServerStreaming :: TestTree
testMissingRequestMessageUnregisteredServerStreaming =
  csTest "unregistered server streaming request without a message is rejected with INTERNAL" client server ([], [], [], [])
  where
    client :: Client -> IO ()
    client c = do
      code <- U.withClientCall c "/feed" 10 (noMessageCall c) >>= statusOf
      code @?= StatusInternal

    server :: Server -> IO ()
    server s = do
      r :: Either GRPCIOError () <-
        U.withServerCall s $ \sc ->
          U.serverWriter s sc mempty $ \(_ :: ServerCall ByteString) (_ :: StreamSend ByteString) ->
            pure (mempty, StatusOk, "")
      case r of
        Left (GRPCIOBadStatusCode StatusInternal _) -> pure ()
        _ -> assertFailure ("expected an INTERNAL rejection, got: " ++ show r)

sendNoMessage :: Client -> RegisteredMethod mt -> IO StatusCode
sendNoMessage c rm = withClientCall c rm 10 (noMessageCall c) >>= statusOf

noMessageCall :: Client -> ClientCall -> IO (Either GRPCIOError [OpRecvResult])
noMessageCall c cc = do
  sent <- runOps (unsafeCC cc) (clientCQ c) [OpSendInitialMetadata mempty, OpSendCloseFromClient]
  case sent of
    Left e -> pure (Left e)
    Right _ -> runOps (unsafeCC cc) (clientCQ c) [OpRecvInitialMetadata, OpRecvMessage, OpRecvStatusOnClient]

statusOf :: Either GRPCIOError [OpRecvResult] -> IO StatusCode
statusOf r = case r of
  Right [_, _, OpRecvStatusOnClientResult _ code _] -> pure code
  _ -> assertFailure ("unexpected result: " ++ show r)

--------------------------------------------------------------------------------
-- Utilities and helpers

waitUntil :: IO Bool -> IO ()
waitUntil p = p >>= \done -> unless done (threadDelay 50000 >> waitUntil p)

is :: (Eq a, Show a, MonadIO m) => m a -> a -> m ()
is act x = act >>= liftIO . (@?= x)

dummyMeta :: MetadataMap
dummyMeta = [("foo", "bar")]

okStatusDetails :: StatusDetails -> StatusDetails
okStatusDetails x
  | (grpcCppVersionMajor, grpcCppVersionMinor) >= (1, 82) = ""
  | otherwise = x

dummyResp :: (ByteString, MetadataMap, StatusCode, StatusDetails)
dummyResp = ("", mempty, StatusOk, StatusDetails "")

dummyHandler ::
  ServerCall a ->
  IO (ByteString, MetadataMap, StatusCode, StatusDetails)
dummyHandler _ = return dummyResp

nop :: (Monad m) => a -> m ()
nop = const (return ())

serverOnlyTest ::
  TestName ->
  ([MethodName], [MethodName], [MethodName], [MethodName]) ->
  (Server -> IO ()) ->
  TestTree
serverOnlyTest nm ms =
  testCase ("Server - " ++ nm) . runTestServer . TestServer (serverConf ms)

clientOnlyTest :: TestName -> (Client -> IO ()) -> TestTree
clientOnlyTest nm =
  testCase ("Client - " ++ nm) . runTestClient . stdTestClient

csTest ::
  TestName ->
  (Client -> IO ()) ->
  (Server -> IO ()) ->
  ([MethodName], [MethodName], [MethodName], [MethodName]) ->
  TestTree
csTest nm c s ms =
  csTest' nm (stdTestClient c) (TestServer (serverConf ms) s)

csTest' :: TestName -> TestClient -> TestServer -> TestTree
csTest' nm tc ts =
  testCase ("Client/Server - " ++ nm) (runClientServer tc ts)

runClientServer :: TestClient -> TestServer -> IO ()
runClientServer tc ts = void (s `concurrently` c)
  where
    -- We use a small delay to give the server a head start
    c = threadDelay 100000 >> runTestClient tc
    s = runTestServer ts

-- | @checkMD msg expected actual@ fails when keys from @expected@ are not in
-- @actual@, or when values differ for matching keys.
checkMD :: String -> MetadataMap -> MetadataMap -> Assertion
checkMD desc expected actual =
  assertEqual desc expected' (actual' `S.intersection` expected')
  where
    expected' = fromList . toList $ expected
    actual' = fromList . toList $ actual

checkReqRslt :: (Show a) => (b -> Assertion) -> Either a b -> Assertion
checkReqRslt = either clientFail

clientFail :: (Show a) => a -> Assertion
clientFail = assertFailure . ("Client error: " ++) . show

data TestClient = TestClient ClientConfig (Client -> IO ())

runTestClient :: TestClient -> IO ()
runTestClient (TestClient conf f) =
  runManaged $ mgdGRPC >>= mgdClient conf >>= liftIO . f

stdTestClient :: (Client -> IO ()) -> TestClient
stdTestClient = TestClient stdClientConf

stdClientConf :: ClientConfig
stdClientConf = ClientConfig "localhost:50051" [] Nothing Nothing

data TestServer = TestServer ServerConfig (Server -> IO ())

runTestServer :: TestServer -> IO ()
runTestServer (TestServer conf f) =
  runManaged $ mgdGRPC >>= mgdServer conf >>= liftIO . f

defServerConf :: ServerConfig
defServerConf = ServerConfig "localhost" 50051 [] [] [] [] [] Nothing

serverConf ::
  ([MethodName], [MethodName], [MethodName], [MethodName]) ->
  ServerConfig
serverConf (ns, cs, ss, bs) =
  defServerConf
    { methodsToRegisterNormal = ns
    , methodsToRegisterClientStreaming = cs
    , methodsToRegisterServerStreaming = ss
    , methodsToRegisterBiDiStreaming = bs
    }

mgdGRPC :: Managed GRPC
mgdGRPC = managed withGRPC

mgdClient :: ClientConfig -> GRPC -> Managed Client
mgdClient conf g = managed $ withClient g conf

mgdServer :: ServerConfig -> GRPC -> Managed Server
mgdServer conf g = managed $ withServer g conf

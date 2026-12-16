{-# LANGUAGE BlockArguments      #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}

module Test.DMQ.SigSubmission.App (tests) where

import Prelude hiding (seq)

import Control.Concurrent.Class.MonadMVar.Strict
import Control.Concurrent.Class.MonadSTM qualified as LazySTM
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay
import Control.Monad.Class.MonadST
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Tracer

import Data.ByteString.Lazy qualified as BSL
import Data.Either (lefts)
import Data.Foldable (traverse_)
import Data.Foldable qualified as Foldable
import Data.Function (on)
import Data.Functor.Identity (runIdentity)
import Data.List (nubBy)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Typeable (Typeable)
import System.Random (mkStdGen)

import Ouroboros.Network.Channel
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)
import Ouroboros.Network.Driver
import Ouroboros.Network.Hashable (Hashable)
import Ouroboros.Network.Protocol.TxSubmission2.Type (NumTxIdsToAck (..))
import Ouroboros.Network.TxSubmission.Inbound.V2

import DMQ.Diffusion.PeerSelection.PeerMetric (PeerMetricState (..),
           TraceLabelPeer (..), announcinessImpl, peerMetricVar)
import DMQ.Diffusion.PeerSelection.PeerMetric qualified as PeerMetric
import DMQ.Policy qualified as Policy
import DMQ.Protocol.SigSubmissionV2.Codec (byteLimitsSigSubmissionV2,
           timeLimitsSigSubmissionV2)
import DMQ.Protocol.SigSubmissionV2.Inbound
import DMQ.Protocol.SigSubmissionV2.Outbound (sigSubmissionV2OutboundPeer)
import DMQ.Protocol.SigSubmissionV2.Type (NumIdsAck (..), SigSubmissionV2)
import DMQ.SigSubmissionV2.Inbound (sigSubmissionInbound)
import DMQ.SigSubmissionV2.Outbound (sigSubmissionOutbound)
import DMQ.SigSubmissionV2.Types

import Test.DMQ.PeerSelection.PeerMetric ()
import Test.DMQ.SigSubmission.Types

import Test.Ouroboros.Network.Data.Signal ()
import Test.Ouroboros.Network.PeerSelection.Instances
import Test.Ouroboros.Network.TxSubmission.Types
import Test.Ouroboros.Network.Utils hiding (debugTracer)

import Test.Tasty
import Test.Tasty.QuickCheck


tests :: TestTree
tests = testGroup "Test.DMQ.SigSubmissionV2.App"
  [ testProperty "sigSubmissionV2"        prop_sigSubmissionV2
  , testProperty "sigSubmissionV2_metric" prop_sigSubmissionV2_metric
  , testProperty "advertised signature size limit" prop_advertisedSigSize
  , testProperty "idle peer reuses its timer until the deadline changes" prop_parkTimer
  ]


prop_advertisedSigSize :: TestSeed -> Property
prop_advertisedSigSize seed = once $ case runSimOrThrow (sigSubmissionSimulation seed st) of
    (received, _, [err])
      | Just (ProtocolErrorSigSizeTooLarge oversized) <- fromException err ->
          conjoin [received === [atLimit], map snd oversized === [aboveLimit]]
    (_, _, errs) ->
      counterexample ("Expected one oversized signature error, got " ++ show errs) False
  where
    aboveLimit = Policy.maxSigSize + 1
    atLimit = Tx 1 Policy.maxSigSize Policy.maxSigSize True Nothing
    oversizedSig = Tx 2 Policy.maxSigSize aboveLimit True Nothing
    st = SigSubmissionState
           (Map.fromList [(1, ([atLimit], Nothing, Nothing)),
                          (2, ([oversizedSig], Nothing, Nothing))])
           Policy.sigDecisionPolicy Policy.sigSubmissionConfig


data ParkTimerEvent = TimerArmedUntil Time
                    | TimerCancelledAt Time
                    | TimerFiredAt Time
  deriving (Eq, Show)

-- | Each pair gives an optional deadline and a cancellation time, in seconds
-- from the start of that interval. The last cancellation terminates the peer.
prop_parkTimer :: TestSeed
               -> NonEmptyList (Maybe (Positive Int), Positive Int)
               -> Property
prop_parkTimer (TestSeed seed) (NonEmpty requests) =
    counterexample ("(deadline, cancellation) schedule " ++ show intervals) $
      checkTimers [] (runSimTrace sim)
  where
    intervals :: [(Maybe Time, Time)]
    intervals = snd (List.mapAccumL absoluteTimes (Time 0) requests)
    absoluteTimes start (deadline, cancellation) =
      let at (Positive seconds) = fromIntegral seconds `addTime` start
          cancelAt = at cancellation
      in  (cancelAt, (at <$> deadline, cancelAt))

    -- Consecutive requests for the same deadline share one timer.
    expected = concat
      [ [ TimerArmedUntil deadline
        , if cancellation < deadline then TimerCancelledAt cancellation
                                     else TimerFiredAt deadline
        ]
      | timer <- NonEmpty.groupBy ((==) `on` fst) intervals
      , (Just deadline, cancellation) <- [NonEmpty.last timer]
      ]

    checkTimers :: [ParkTimerEvent] -> SimTrace () -> Property
    checkTimers observed (SimTrace at _ _ event rest) =
      case event of
        EventTimerCreated _ _ expiry -> checkTimers (TimerArmedUntil expiry : observed) rest
        EventTimerCancelled {}       -> checkTimers (TimerCancelledAt at : observed) rest
        EventTimerFired {}           -> checkTimers (TimerFiredAt at : observed) rest
        _                            -> checkTimers observed rest
    checkTimers observed end = case traceResult True end of
      Left err -> counterexample (show err) False
      Right () -> reverse observed === expected

    sim :: IOSim s ()
    sim = do
      -- The test thread publishes an absolute deadline and bumps the counter
      -- to wake the inbound peer. With no deadline, the peer parks without a timer.
      schedule <- newTVarIO (0, Nothing)
      control <- newTVarIO Continue
      mempool <- emptyMempool
      duplicates <- LazySTM.newTVarIO []
      shared <- newSharedTxStateVar emptySharedTxState
      registry <- newPeerTxRegistry (mkStdGen seed) (pure (const False))
      counters <- newTxSubmissionCountersVar mempty
      withPeer Policy.sigDecisionPolicy Policy.sigSubmissionConfig
               (getMempoolReader mempool) shared registry counters (0 :: Int) $
        \(api :: PeerTxAPI (IOSim s) TxId (Tx TxId)) -> do
        let wake deadline =
              atomically $ modifyTVar schedule $ \(seen, _) -> (seen + 1, deadline)

            runInterval (deadline, cancellation) = do
              now <- getMonotonicTime
              let half = (cancellation `diffTime` now) / 2
              wake deadline
              threadDelay half
              -- Revisit the same deadline halfway through the interval.
              -- A timer still pending at this wake should stay armed.
              wake deadline
              threadDelay half

            -- Give the inbound loop the remaining delay each time it parks.
            -- The counter controls when it rechecks the deadline. Its timer
            -- can fire in IOSim while the peer is still parked.
            parked = api {
                runNextPeerAction = \now _ st -> do
                  (seen, deadline) <- readTVarIO schedule
                  pure (ResolvedDoNothing ((`diffTime` now) <$> deadline) WakeCounter seen, st)
              , awaitPark = \_ seen _ _ -> do
                  (current, _) <- readTVar schedule
                  check (current /= seen)
              }
            SigSubmissionInboundPipelined start =
              sigSubmissionInbound nullTracer Policy.sigDecisionPolicy
                (getMempoolWriter duplicates mempool) getTxSize
                parked PeerMetric.nullMetrics (readTVar control)
        withAsync start $ \peer -> do
          traverse_ runInterval intervals
          -- Terminate ends the final interval. Before returning SendMsgDone,
          -- the peer must cancel any timer that is still pending.
          atomically $ writeTVar control Terminate
          wait peer >>= \case
            SendMsgDone finish -> finish
            _ -> fail "expected the parked peer to terminate"


-- | Tests overall sig submission semantics.
-- This property test is the same as for tx submission v1. We need this to know
-- we didn't regress.
--
prop_sigSubmissionV2 :: TestSeed -> SigSubmissionState -> Property
prop_sigSubmissionV2 seed st@SigSubmissionState { peerMap = peers } =
    let tr = runSimTrace (sigSubmissionSimulation seed st)
        numPeersWithWronglySizedSig :: Int
        numPeersWithWronglySizedSig =
          foldr
            (\(sigs, _, _) r ->
              case List.find (\sig -> getTxSize sig /= getTxAdvSize sig) sigs of
                Just {} -> r + 1
                Nothing -> r
            ) 0 peers
    in
        label ("number of peers: " ++ renderRanges 3 (Map.size peers))
      . label ("number of sigs: "
              ++
              renderRanges 10
                ( Set.size
                . foldMap (Set.fromList . (\(sigs, _, _) -> getTxId <$> sigs))
                $ Map.elems peers
                ))
      . label ("number of peers with wrongly sized sig: "
             ++ show numPeersWithWronglySizedSig)
      $ case traceResult True tr of
         Left e ->
             counterexample (show e)
           . counterexample (ppTrace tr)
           $ False
         Right (inmp, outmps, _) ->
             counterexample (ppTrace tr)
           $ conjoin (validate inmp `map` outmps)
  where
    validate :: [Tx TxId] -- the inbound mempool
             -> [Tx TxId] -- one of the outbound mempools
             -> Property
    validate inmp outmp =
       let outUniqueSigIds = nubBy (on (==) getTxId) outmp
           outValidSigs    = filterValidSigs outmp
       in
       case ( length outUniqueSigIds == length outmp
            , length outValidSigs == length outmp
            ) of
         x@(True, True) ->
           -- If we are presented with a stream of unique sigids for valid
           -- signatures the inbound signatures should match the outbound
           -- signatures exactly.
             counterexample (show x)
           . counterexample (show inmp)
           . counterexample (show outmp)
           $ checkMempools inmp (take (length inmp) outValidSigs)

         x@(True, False) | Nothing <- List.find (\sig -> getTxAdvSize sig /= getTxSize sig) outmp  ->
           -- If we are presented with a stream of unique sigids then we should have
           -- fetched all valid signatures if all sigs have valid sizes.
             counterexample (show x)
           . counterexample (show inmp)
           . counterexample (show outValidSigs)

           $ checkMempools inmp (take (length inmp) outValidSigs)
                         | otherwise ->
             -- If there's one sig with an invalid size, we will download only
             -- some of them, but we don't guarantee how many we will download.
             --
             -- This is ok, the peer is cheating.
             property True


         x@(False, True) ->
           -- If we are presented with a stream of valid sigids then we should have
           -- fetched some version of those signatures.
             counterexample (show x)
           . counterexample (show inmp)
           . counterexample (show outmp)
           $ checkMempools (map getTxId inmp)
                           (take (length inmp)
                                 (getTxId <$> filterValidSigs outUniqueSigIds))

         (False, False) ->
           -- If we are presented with a stream of valid and invalid Sigs with
           -- duplicate sigids we're content with completing the protocol
           -- without error.
           property True


sigSubmissionSimulation :: forall s.
                           TestSeed
                        -> SigSubmissionState
                        -> IOSim s ([Tx TxId], [[Tx TxId]], [SomeException])
                        -- ^ inbound and outbound mempools and inbound peer failures
sigSubmissionSimulation seed (SigSubmissionState state sigDecisionPolicy sigConfig) = do
  state' <- traverse (\(sigs, mbOutDelay, mbInDelay) -> do
                      let mbOutDelayTime = getSmallDelay . getPositive <$> mbOutDelay
                          mbInDelayTime  = getSmallDelay . getPositive <$> mbInDelay
                      controlMessageVar <- newTVarIO Continue
                      return ( sigs
                             , controlMessageVar
                             , mbOutDelayTime
                             , mbInDelayTime
                             )
                    )
                    state

  state'' <- traverse (\(sigs, var, mbOutDelay, mbInDelay) -> do
                       return ( sigs
                              , readTVar var
                              , mbOutDelay
                              , mbInDelay
                              )
                    )
                    state'

  let simDelayTime = Map.foldl' (\m (sigs, _, mbInDelay, mbOutDelay) ->
                                  max m ( fromMaybe 1 (max <$> mbInDelay <*> mbOutDelay)
                                        * realToFrac (length sigs `div` 4)
                                        )
                                )
                                0
                                state''
      controlMessageVars = (\(_, x, _, _) -> x)
                        <$> Map.elems state'

  withAsync
    (do threadDelay (simDelayTime + 1100)
        atomically (traverse_ (`writeTVar` Terminate) controlMessageVars)
    ) \_ -> do
      let tracer :: forall a. (Show a, Typeable a) => Tracer (IOSim s) a
          tracer = dynamicTracer <> sayTracer
      runSigSubmissionV2 tracer tracer seed state'' sigDecisionPolicy sigConfig


filterValidSigs :: [Tx TxId] -> [Tx TxId]
filterValidSigs
  = filter getTxValid
  . takeWhile (\Tx{getTxSize, getTxAdvSize} -> getTxSize == getTxAdvSize)


-- | Check that the inbound mempool contains all outbound `sig`s as a proper
-- subsequence.  It might contain more `sig`s from other peers.
--
checkMempools :: Eq sig
              => [sig] -- inbound mempool
              -> [sig] -- outbound mempool
              -> Bool
checkMempools _  []    = True  -- all outbound `sig` were found in the inbound
                               -- mempool
checkMempools [] (_:_) = False -- outbound mempool contains `sig`s which were
                               -- not transferred to the inbound mempool
checkMempools (i : is') os@(o : os')
  | i == o
  = checkMempools is' os'

  | otherwise
  -- `_i` is not present in the outbound mempool, we can skip it.
  = checkMempools is' os


runSigSubmissionV2
  :: forall m peeraddr sigid.
     ( MonadAsync       m
     , MonadDelay       m
     , MonadEvaluate    m
     , MonadFork        m
     , MonadLabelledSTM m
     , MonadMVar        m
     , MonadMask        m
     , MonadST          m
     , MonadSay         m
     , MonadThrow  (STM m)
     , MonadTime        m
     , MonadTimer       m
     , MonadTraceSTM    m
     , Show peeraddr
     , Ord peeraddr
     , Hashable peeraddr
     , Typeable peeraddr

     , sigid ~ Int
     )
  => Tracer m (String, TraceSendRecv (SigSubmissionV2 sigid (Tx sigid)))
  -> Tracer m (TraceTxLogic peeraddr sigid (Tx sigid))
  -> TestSeed
  -> Map peeraddr ( [Tx sigid]
                  , ControlMessageSTM m
                  , Maybe DiffTime
                  , Maybe DiffTime
                  )
  -> TxDecisionPolicy
  -> TxSubmissionConfig
  -> m ([Tx sigid], [[Tx sigid]], [SomeException])
  -- ^ inbound and outbound mempools and inbound peer failures
runSigSubmissionV2 tracer tracerSigLogic (TestSeed seed) st0 sigDecisionPolicy sigConfig = do
    st <- traverse (\(b, c, d, e) -> do
        mempool <- newMempool b
        (outChannel, inChannel) <- createConnectedChannels
        return (mempool, c, d, e, outChannel, inChannel)
        ) st0
    inboundMempool <- emptyMempool
    sharedSigStateVar <- newSharedTxStateVar emptySharedTxState
    traceTVarIO sharedSigStateVar \_ -> return . TraceDynamic . SigStateTrace
    labelTVarIO sharedSigStateVar "shared-sig-state"
    sigPeerRegistry <- newPeerTxRegistry (mkStdGen seed) (pure (const False))
    sigCountersVar <- newTxSubmissionCountersVar mempty
    duplicateSigsVar <- LazySTM.newTVarIO []

    withAsync (txCountersThreadV2 sigDecisionPolicy sigConfig sayTracer tracerSigLogic
                                  sigCountersVar sharedSigStateVar sigPeerRegistry) $ \a -> do
      let outbounds = (\(addr, (mempool, _, outDelay, _, outChannel, _)) -> do
                      labelThisThread ("outbound-" ++ show addr)
                      let outbound = sigSubmissionOutbound
                                       (mkTracer $ say . show)
                                       (NumIdsAck $ getNumTxIdsToAck $ maxNumUnacknowledgedTxIds sigConfig)
                                       (getMempoolReader mempool)
                                       (maxBound :: TestVersion)
                      runPeerWithLimits
                        (("OUTBOUND " ++ show addr,) `contramap` tracer)
                        sigSubmissionCodec2
                        (byteLimitsSigSubmissionV2 (fromIntegral . BSL.length))
                        timeLimitsSigSubmissionV2
                        (maybe id delayChannel outDelay outChannel)
                        (sigSubmissionV2OutboundPeer outbound)
                    )
                   <$> Map.assocs st

      let inbounds = (\(addr, (_, ctrlMsgSTM, _, inDelay, _, inChannel)) -> do
                       labelThisThread ("inbound-" ++ show addr)
                       withPeer sigDecisionPolicy sigConfig
                                (getMempoolReader inboundMempool)
                                sharedSigStateVar
                                sigPeerRegistry
                                sigCountersVar
                                addr $ \(api :: PeerTxAPI m TxId (Tx TxId))-> do
                                  let inbound = sigSubmissionInbound
                                                  verboseTracer
                                                  sigDecisionPolicy
                                                  (getMempoolWriter duplicateSigsVar inboundMempool)
                                                  getTxSize
                                                  api
                                                  PeerMetric.nullMetrics
                                                  ctrlMsgSTM
                                  runPipelinedPeerWithLimits
                                    (("INBOUND " ++ show addr,) `contramap` verboseTracer)
                                    sigSubmissionCodec2
                                    (byteLimitsSigSubmissionV2 (fromIntegral . BSL.length))
                                    timeLimitsSigSubmissionV2
                                    (maybe id delayChannel inDelay inChannel)
                                    (sigSubmissionV2InboundPeerPipelined inbound)
                    ) <$> Map.assocs st

      -- Run servers
      withAsyncAll (inbounds `zip` outbounds) $ \as -> do
        results <- waitAllInbounds as
        -- cancel decision logic thread
        cancel a

        inmp <- readMempool inboundMempool
        let outmp = map (\(sigs, _, _, _) -> sigs)
                  $ Map.elems st0

        return (inmp, outmp, lefts results)
  where
    waitAllInbounds :: [(Async m x, Async m x)] -> m [Either SomeException x]
    waitAllInbounds [] = return []
    waitAllInbounds ((inbound, outbound):as) = do
      r <- waitCatch inbound
      -- cancel outbound as soon as the inbound exits
      cancel outbound
      rs <- waitAllInbounds as
      return (r : rs)

    withAsyncAll :: [(m a, m a)]
                 -> ([(Async m a, Async m a)] -> m b)
                 -> m b
    withAsyncAll xs0 action = go [] xs0
      where
        go as []         = action (reverse as)
        go as ((x,y):xs) = withAsync x (\a -> withAsync y (\b -> go ((a, b):as) xs))


-- | The peer address type used in the simulation.  All trace-event type
-- aliases below are parameterised by this alias so that a change to the peer
-- address type causes a compile error rather than silently emptying the traces.
type SimPeerAddr = Int

-- | Dynamic-trace type for inbound protocol events (emitted by the per-peer
-- protocol tracer in 'runSigSubmissionV2WithMetric').
type SimProtocolEvent = TraceLabelPeer SimPeerAddr
                          (TraceSendRecv (SigSubmissionV2 TxId (Tx TxId)))

-- | Dynamic-trace type for sigid announcements as the peer metric sees them:
-- the peer, the time the announcement is stamped with and the announced
-- sigids.
--
-- Note: this is deliberately not derived from 'SimProtocolEvent'.
-- 'sigSubmissionInbound' stamps an announcement with the time at which it
-- /collects/ the pipelined @MsgReplySigIds@ reply, which can be strictly later
-- than the time that reply was decoded off the wire — e.g. while the
-- application is still blocked on an earlier reply of a peer behind a delayed
-- channel.  Both times feed the pruning cut-offs of 'reportSigIdsImpl' and
-- 'reportSigImpl', so a model driven by the wire time prunes at a different
-- boundary than the implementation and disagrees whenever an entry falls
-- between the two.
type SimAnnouncedEvent = TraceLabelPeer SimPeerAddr (Time, [TxId])

-- | Dynamic-trace type for inbound application-layer events (emitted by the
-- per-peer application tracer in 'runSigSubmissionV2WithMetric').
type SimAppEvent = TraceLabelPeer SimPeerAddr
                    (TraceTxSubmissionInbound TxId (Tx TxId))

-- | Dynamic-trace type for metric state snapshots (emitted by 'traceTVarIO'
-- on the peer-metric TVar in 'runSigSubmissionV2WithMetric').
type SimMetricSnapshot = PeerMetricState TxId SimPeerAddr

-- | Unified event type emitted into the dynamic trace so that peer events and
-- metric snapshots are extracted in a single ordered pass.  Using a single
-- 'selectTraceEventsDynamicWithTime' call preserves the in-thread interleaving
-- (sig_add → snapshot → sig_add → snapshot …) that separate calls would lose.
data SimTraceEvent
  = SimProtocolEvent  SimProtocolEvent
  | SimAnnouncedEvent SimAnnouncedEvent
  | SimAppEvent       SimAppEvent
  | SimMetricSnapshot SimMetricSnapshot
  deriving Show


sigSubmissionSimulationWithMetric
  :: forall s.
     TestSeed
  -> PeerMetric.PeerMetricConfiguration
  -> SigSubmissionState
  -> IOSim s ([Tx TxId], [[Tx TxId]])
sigSubmissionSimulationWithMetric seed config (SigSubmissionState state sigDecisionPolicy sigConfig) = do
  state' <- traverse (\(sigs, mbOutDelay, mbInDelay) -> do
                       let mbOutDelayTime = getSmallDelay . getPositive <$> mbOutDelay
                           mbInDelayTime  = getSmallDelay . getPositive <$> mbInDelay
                       controlMessageVar <- newTVarIO Continue
                       return ( sigs
                              , controlMessageVar
                              , mbOutDelayTime
                              , mbInDelayTime
                              )
                      )
                      state

  state'' <- traverse (\(sigs, var, mbOutDelay, mbInDelay) ->
                        return ( sigs
                               , readTVar var
                               , mbOutDelay
                               , mbInDelay
                               )
                      )
                      state'

  let simDelayTime = Map.foldl' (\m (sigs, _, mbInDelay, mbOutDelay) ->
                                  max m ( fromMaybe 1 (max <$> mbInDelay <*> mbOutDelay)
                                        * realToFrac (length sigs `div` 4)
                                        )
                                )
                                0
                                state''
      controlMessageVars = (\(_, x, _, _) -> x)
                        <$> Map.elems state'

  withAsync
    (do threadDelay (simDelayTime + 1100)
        atomically (traverse_ (`writeTVar` Terminate) controlMessageVars)
    ) \_ -> do
      let tracer :: forall a. (Show a, Typeable a) => Tracer (IOSim s) a
          tracer = dynamicTracer <> sayTracer
      runSigSubmissionV2WithMetric tracer tracer seed config state'' sigDecisionPolicy sigConfig


-- | Variant of 'runSigSubmissionV2' that wires a real 'PeerMetric' into each
-- inbound peer and registers a 'traceTVarIO' callback so that every
-- meaningful change to the metric state is emitted into the IOSim dynamic
-- trace as a 'SimMetricSnapshot'.
--
-- It also wraps 'applyReceivedTxIds' so that each announcement is emitted as
-- a 'SimAnnouncedEvent' carrying the time the metric stamps it with.  The
-- inbound protocol tracer emits 'SimProtocolEvent' and the application tracer
-- emits 'SimAppEvent'; 'prop_sigSubmissionV2_metric' consumes all but the
-- former.
runSigSubmissionV2WithMetric
  :: forall s.
     Tracer (IOSim s) (String, TraceSendRecv (SigSubmissionV2 TxId (Tx TxId)))
  -> Tracer (IOSim s) (TraceTxLogic SimPeerAddr TxId (Tx TxId))
  -> TestSeed
  -> PeerMetric.PeerMetricConfiguration
  -> Map SimPeerAddr ( [Tx TxId]
                     , ControlMessageSTM (IOSim s)
                     , Maybe DiffTime
                     , Maybe DiffTime
                     )
  -> TxDecisionPolicy
  -> TxSubmissionConfig
  -> IOSim s ([Tx TxId], [[Tx TxId]])
runSigSubmissionV2WithMetric tracer tracerSigLogic (TestSeed seed) config st0 sigDecisionPolicy sigConfig = do
    st <- traverse (\(b, c, d, e) -> do
        mempool <- newMempool b
        (outChannel, inChannel) <- createConnectedChannels
        return (mempool, c, d, e, outChannel, inChannel)
        ) st0
    inboundMempool <- emptyMempool
    sharedSigStateVar <- newSharedTxStateVar emptySharedTxState
    traceTVarIO sharedSigStateVar \_ -> return . TraceDynamic . SigStateTrace
    labelTVarIO sharedSigStateVar "shared-sig-state"
    sigPeerRegistry <- newPeerTxRegistry (mkStdGen seed) (pure (const False))
    sigCountersVar <- newTxSubmissionCountersVar mempty
    duplicateSigsVar <- LazySTM.newTVarIO []

    peerMetric <- PeerMetric.mkPeerMetric
    traceTVarIO (peerMetricVar peerMetric) $ \prev new ->
      pure $ case prev of
        Just p | PeerMetric.announcinessImpl p == PeerMetric.announcinessImpl new
               -> DontTrace
        _      -> TraceValue (Just (SimMetricSnapshot new)) (Just $ show new)

    withAsync (txCountersThreadV2 sigDecisionPolicy sigConfig sayTracer tracerSigLogic
                                  sigCountersVar sharedSigStateVar sigPeerRegistry) $ \a -> do
      let outbounds = (\(addr, (mempool, _, outDelay, _, outChannel, _)) -> do
                      labelThisThread ("outbound-" ++ show addr)
                      let outbound = sigSubmissionOutbound
                                       (mkTracer $ say . show)
                                       (NumIdsAck $ getNumTxIdsToAck $ maxNumUnacknowledgedTxIds sigConfig)
                                       (getMempoolReader mempool)
                                       (maxBound :: TestVersion)
                      runPeerWithLimits
                        (("OUTBOUND " ++ show addr,) `contramap` tracer)
                        sigSubmissionCodec2
                        (byteLimitsSigSubmissionV2 (fromIntegral . BSL.length))
                        timeLimitsSigSubmissionV2
                        (maybe id delayChannel outDelay outChannel)
                        (sigSubmissionV2OutboundPeer outbound)
                    )
                   <$> Map.assocs st

      let inbounds = (\(addr, (_, ctrlMsgSTM, _, inDelay, _, inChannel)) -> do
                       labelThisThread ("inbound-" ++ show addr)
                       withPeer sigDecisionPolicy sigConfig
                                (getMempoolReader inboundMempool)
                                sharedSigStateVar
                                sigPeerRegistry
                                sigCountersVar
                                addr $ \(api :: PeerTxAPI (IOSim s) TxId (Tx TxId)) -> do
                                  let simTracer :: Tracer (IOSim s) SimTraceEvent
                                      simTracer = dynamicTracer <> sayTracer

                                      -- `sigSubmissionInbound` reports received
                                      -- sigids to the peer metric and passes the
                                      -- very same time and sigids on to
                                      -- `applyReceivedTxIds`; wrapping the latter
                                      -- is what makes the time the metric is
                                      -- stamped with observable, see
                                      -- 'SimAnnouncedEvent'.
                                      api' = api {
                                          applyReceivedTxIds = \time blockingWait_m numIdsToReq sigids peerState -> do
                                            traceWith simTracer
                                              (SimAnnouncedEvent
                                                (TraceLabelPeer addr (time, fst <$> sigids)))
                                            applyReceivedTxIds api time blockingWait_m numIdsToReq sigids peerState
                                        }

                                      inbound = sigSubmissionInbound
                                                  (contramap (SimAppEvent . TraceLabelPeer addr)
                                                    simTracer)
                                                  sigDecisionPolicy
                                                  (getMempoolWriter duplicateSigsVar inboundMempool)
                                                  getTxSize
                                                  api'
                                                  (PeerMetric.hoist
                                                    (TraceLabelPeer addr . runIdentity)
                                                    (PeerMetric.reportMetric
                                                      config
                                                      peerMetric))
                                                  ctrlMsgSTM
                                  runPipelinedPeerWithLimits
                                    (contramap (SimProtocolEvent . TraceLabelPeer addr)
                                      simTracer)
                                    sigSubmissionCodec2
                                    (byteLimitsSigSubmissionV2 (fromIntegral . BSL.length))
                                    timeLimitsSigSubmissionV2
                                    (maybe id delayChannel inDelay inChannel)
                                    (sigSubmissionV2InboundPeerPipelined inbound)
                    ) <$> Map.assocs st

      withAsyncAll (inbounds `zip` outbounds) $ \as -> do
        _ <- waitAllInbounds as
        cancel a

        inmp <- readMempool inboundMempool
        let outmp = map (\(sigs, _, _, _) -> sigs)
                  $ Map.elems st0

        return (inmp, outmp)
  where
    waitAllInbounds :: [(Async (IOSim s) x, Async (IOSim s) x)] -> IOSim s [Either SomeException x]
    waitAllInbounds [] = return []
    waitAllInbounds ((inbound, outbound):as) = do
      r <- waitCatch inbound
      cancel outbound
      rs <- waitAllInbounds as
      return (r : rs)

    withAsyncAll :: [(IOSim s a, IOSim s a)]
                 -> ([(Async (IOSim s) a, Async (IOSim s) a)] -> IOSim s b)
                 -> IOSim s b
    withAsyncAll xs0 action = go [] xs0
      where
        go as []         = action (reverse as)
        go as ((x,y):xs) = withAsync x (\a -> withAsync y (\b -> go ((a, b):as) xs))


-- | Checks that on every 'SimMetricSnapshot' in the merged trace the actual
-- 'announcinessImpl' agrees with the pure model rebuilt from
-- 'SimAnnouncedEvent' and 'SimAppEvent' events seen so far.
prop_sigSubmissionV2_metric :: TestSeed
                            -> PeerMetric.PeerMetricConfiguration
                            -> SigSubmissionState
                            -> Property
prop_sigSubmissionV2_metric seed config st@SigSubmissionState { peerMap = peers } =
    let tr = runSimTrace (sigSubmissionSimulationWithMetric seed config st)
    in  label ("number of peers: " ++ renderRanges 3 (Map.size peers))
      $ counterexample (ppTrace tr)
      $ case traceResult True tr of
          Left e ->
              counterexample (show e)
            . counterexample (ppTrace tr)
            $ False
          Right _ ->
            let events       = selectTraceEventsDynamicWithTime @_ @SimTraceEvent tr
                numSnapshots = length
                             . filter
                                 (\case
                                   (_, SimMetricSnapshot{}) -> True
                                   _ -> False
                                 )
                             $ events
                numAppEvents = length
                             . filter
                                 (\case
                                   (_, SimAppEvent{}) -> True
                                   _ -> False
                                 )
                             $ events
                anyNonEmpty  = any
                                (\case
                                  (_, SimMetricSnapshot sn) ->
                                        not (Map.null (announcinessImpl sn))
                                  _ -> False
                                )
                                events
            in  classify (numSnapshots > 0) "metric fired"
              . classify anyNonEmpty        "non-empty announciness observed"
              . label ("snapshots: "    ++ renderRanges  10 numSnapshots)
              . label ("mempool adds: " ++ renderRanges 100 numAppEvents)
              $ checkTrace config events


-- ---------------------------------------------------------------------------
-- Pure model
-- ---------------------------------------------------------------------------

-- | State of the pure model, mirroring the two-stage bookkeeping inside
-- 'reportSigImpl': first we record when each peer announced each sigid, then
-- on acceptance we move the entry into the accepted window.
data PureModelState = PureModelState
  { announced :: Map (TxId, SimPeerAddr) Time
    -- ^ (sigid, peer) → time the peer first announced the sigid
  , accepted  :: Map TxId (Time, SimPeerAddr)
    -- ^ accepted sigs still within the time window: sigid → (time, peer)
  }

emptyPureModelState :: PureModelState
emptyPureModelState = PureModelState Map.empty Map.empty

-- | Advance the pure model when a peer announces sigids.  The event records
-- the sigids together with the time that 'sigSubmissionInbound' stamps them
-- with, which is the time the metric uses as well.
--
-- Mirrors 'reportSigIdsImpl': prune stale per-peer announced entries (those
-- older than @timeWindowToKeep@ relative to the new announcement time) before
-- inserting the fresh ones.  Without this, the model diverges from production
-- when a channel delay pushes the gap between two consecutive announcements
-- for the same peer beyond the window.
--
updatePureModelOnSigAnnounced
  :: PeerMetric.PeerMetricConfiguration
  -> SimAnnouncedEvent
  -> PureModelState
  -> PureModelState
updatePureModelOnSigAnnounced
    (PeerMetric.PeerMetricConfiguration window)
    (TraceLabelPeer addr (t, sigids))
    st =
    -- Mirror reportSigIdsImpl: pruning only happens when reportSigIds is
    -- called.
    let threshold  = (-window) `addTime` t
        announced' = Map.filterWithKey
                       (\(_, a) tann -> a /= addr || tann > threshold)
                       (announced st)
    in  st { announced = Foldable.foldl' (\m sigid -> Map.insert (sigid, addr) t m)
                                         announced' sigids }


-- | Advance the pure model when on mempool submission result.  Only
-- 'TraceTxInboundAddedToMempool' matters: it moves the sigid from the
-- announced set into the accepted window.
--
-- Note: the model is simple but good enough to provide the same announciness
-- metrics as the production implementation.  For example we never evacuate
-- entries from `announced`, but we make sure we insert and prune `accepted`
-- map in a way to make the mode faithful.
--
updatePureModelOnMempoolResult
  :: PeerMetric.PeerMetricConfiguration
  -> SimAppEvent
  -> PureModelState
  -> PureModelState

-- valid signatures:
-- * prune old entries
-- * insert new entry
updatePureModelOnMempoolResult
    (PeerMetric.PeerMetricConfiguration window)
    (TraceLabelPeer addr (TraceTxInboundAddedToMempool sigids _))
    st0
    =
    Foldable.foldl' fn st0 sigids
  where
    fn st sigid =
      case Map.lookup (sigid, addr) (announced st) of
        Nothing -> st
        Just t  ->
          let accepted'  = Map.filter (\(time, _) -> time > (-window) `addTime` t) (accepted st)
              accepted'' = Map.insert sigid (t, addr) accepted'
          in  st { accepted = accepted'' }

-- invalid signatures:
-- * prune old entries
updatePureModelOnMempoolResult
    (PeerMetric.PeerMetricConfiguration window)
    (TraceLabelPeer addr (TraceTxInboundRejectedFromMempool sigids _))
    st0
    =
    Foldable.foldl' fn st0 sigids
  where
    fn st sigid =
      case Map.lookup (sigid, addr) (announced st) of
        Nothing -> st
        Just t  ->
          let accepted' = Map.filter (\(time, _) -> time > (-window) `addTime` t) (accepted st)
          in  st { accepted = accepted' }

-- any other `TraceTxSubmissionInbound` event can be ignored
updatePureModelOnMempoolResult _ _ st = st


-- | Derive announciness counts from the pure model state.
--
expectedAnnounciness :: PureModelState -> Map SimPeerAddr Int
expectedAnnounciness PureModelState { accepted } =
  Map.fromListWith (+) [ (peer, 1) | (_, peer) <- Map.elems accepted ]


-- ---------------------------------------------------------------------------
-- Trace checking
-- ---------------------------------------------------------------------------

-- | Fold over the ordered event stream, updating the pure model on peer events
-- and asserting agreement on metric snapshots.
checkTrace
  :: PeerMetric.PeerMetricConfiguration
  -> [(Time, SimTraceEvent)]
  -> Property
checkTrace config evs =
    case Foldable.foldl' step (emptyPureModelState, property True, 0) evs of
      (_, prop, maxScore) ->
        label ("max score: " ++ renderRanges 2 maxScore) prop
  where
    step :: (PureModelState, Property, Int)
         -> (Time, SimTraceEvent)
         -> (PureModelState, Property, Int)
    -- protocol events are traced to make counterexamples readable; the model
    -- must not take announcement times from them, see 'SimAnnouncedEvent'.
    step acc                  (_, SimProtocolEvent _)      = acc
    step (st, prop, maxScore) (_, SimAnnouncedEvent event) = (updatePureModelOnSigAnnounced config event st, prop, maxScore)
    step (st, prop, maxScore) (_, SimAppEvent event)       = (updatePureModelOnMempoolResult config event st, prop, maxScore)
    step (st, prop, maxScore) (t, SimMetricSnapshot snapshot) =
      let expected  = expectedAnnounciness st
          actual    = announcinessImpl snapshot
          maxScore' = if Map.null actual then maxScore else maximum actual
      in  ( st
          , prop .&&. ( counterexample ("property violated at " ++ show t)
                      . counterexample ("actual:   " ++ show actual)
                      . counterexample ("expected: " ++ show expected)
                      $ actual === expected
                      )
          , maxScore'
          )

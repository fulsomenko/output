{-# LANGUAGE DeriveGeneric #-}

-- | Runtime scheduler selection.
--
-- 'SRSAlgorithm' is typeclass-polymorphic, so call sites that choose an
-- algorithm from user settings need a concrete type to dispatch on. This
-- module provides that choice type plus the 'SRSAlgorithm' instance that
-- forwards to the SM-2 or FSRS implementation.
module Output.Algorithm.Registry
    ( AlgorithmChoice(..)
    , algorithmFromScheduler
    ) where

import GHC.Generics (Generic)

import Output.Algorithm.SRS (SRSAlgorithm(..))
import Output.Algorithm.SpacedRepetition (SM2, defaultSM2)
import Output.Algorithm.FSRS (FSRS, defaultFSRS)
import Output.Domain.Settings (SchedulerKind(..))

-- | Concrete scheduler choice for runtime dispatch.
data AlgorithmChoice
    = AlgorithmSM2
    | AlgorithmFSRS
    deriving (Show, Eq, Generic)

algorithmFromScheduler :: SchedulerKind -> AlgorithmChoice
algorithmFromScheduler SM2  = AlgorithmSM2
algorithmFromScheduler FSRS = AlgorithmFSRS

instance SRSAlgorithm AlgorithmChoice where
    calculateReview AlgorithmSM2 state quality now =
        calculateReview (defaultSM2 :: SM2) state quality now
    calculateReview AlgorithmFSRS state quality now =
        calculateReview defaultFSRS state quality now

    initializeCard AlgorithmSM2 vid now =
        initializeCard (defaultSM2 :: SM2) vid now
    initializeCard AlgorithmFSRS vid now =
        initializeCard defaultFSRS vid now
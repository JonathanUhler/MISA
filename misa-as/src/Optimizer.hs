module Optimizer (Opt(..), allOpts, optimizeSecs) where


import Encoder (jriReaches, labelAddrs, layoutWith, statSize, uniqueLabels)
import Grammar

import qualified Data.Map as Map
import qualified Data.Set as Set


data Opt = JriRewritesOpt
  deriving (Show, Enum, Bounded, Eq)


allOpts :: [Opt]
allOpts = [minBound..maxBound :: Opt]


optimizeSecs :: [Opt] -> [(Label, Program)] -> [(Label, Program)]
optimizeSecs opts secs = [(name, foldl (flip runPass) stats opts) | (name, stats) <- secs]


runPass :: Opt -> Program -> Program
runPass JriRewritesOpt = rewriteJris


labelBranch :: Inst -> Maybe (CmpFlag, Label)
labelBranch (JmpiInst cmp (LabelImm _ label)) = Just (cmp, label)
labelBranch (GotoInst     (LabelImm _ label)) = Just (ALWAYS, label)
labelBranch _                                 = Nothing


rewriteJris :: Program -> Program
rewriteJris stats = zipWith rewrite [0..] stats
  where
    indexed    = zip [0 :: Int ..] stats
    unique     = uniqueLabels stats
    candidates = Set.fromList [index | (index, InstStat inst) <- indexed,
                                       Just (_, label) <- [labelBranch inst],
                                       Set.member label unique]
    short      = settle candidates

    settle current
      | next == current = current
      | otherwise       = settle next
      where sizes  = [if Set.member index current then 2 else statSize stat
                       | (index, stat) <- indexed]
            addrs  = layoutWith sizes
            labels = labelAddrs stats addrs
            next   = Set.fromList [index | ((index, InstStat inst), addr) <- zip indexed addrs,
                                           Set.member index current,
                                           Just (_, label) <- [labelBranch inst],
                                           Just target <- [Map.lookup label labels],
                                           jriReaches (target - addr)]

    rewrite index (InstStat inst)
      | Set.member index short, Just (cmp, label) <- labelBranch inst
      = InstStat (JriInst cmp (LabelImm Full label))
    rewrite _ stat = stat

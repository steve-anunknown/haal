{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}

{- | Copyright: (c) 2025-2026 Joshua Moerman, Open Universiteit
SPDX-License-Identifier: BSD-3-Clause

This file is ported from https://git.cs.ou.nl/joshua.moerman/mealy-decompose.
It implements the splitting tree algorithm [1] for computing all
separating sequences efficiently. This can be used as a characterisation
set for the W-method, or as the basis of the HSI-method. The splitting
tree algorithm is derived from Hopcroft's minimisation algorithm [2].
The HSI method itself was first described in [3], although their algorithm
does not use the efficient splitting tree algorithm.

(1) "Minimal Separating Sequences for All Pairs of States", 2016,
Rick Smetsers, Joshua Moerman & David N. Jansen.
https://doi.org/10.1007/978-3-319-30000-9_14

(2) "An n log n algorithm for minimizing states in a finite automaton", 1971,
John Hopcroft.
https://doi.org/10.1016/B978-0-12-417750-5.50022-1

(3) "Selecting Test Sequences For Partially-Specified Nondeterministic Finite State Machines", 1994,
Gang Luo, Alexandre Petrenko, Gregor V. Bochmann.
https://doi.org/10.1007/978-0-387-34883-4_6
-}
module Haal.EquivalenceOracle.HSIMethod (
    -- * HSI-method Equivalence Oracle
    HSIMethod,
    mkHSIMethod,

    -- * State cover
    computePrefixes,

    -- * State characteriser
    stateIdentifierFor,

    -- * Helper functions
    splittingTreeMealy,
) where

import Control.Monad.State (MonadState (..), evalState, gets, modify')
import Data.Coerce (coerce)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Haal.BlackBox (Automaton (..), Finite, FiniteOrd, accessSequences)
import Haal.EquivalenceOracle (EquivalenceOracle (..))
import Haal.EquivalenceOracle.WMethod (WMethodConfig (..))
import Data.Semigroup (Max(Max), Arg (Arg))

-- | The 'HSIMethod' type represents the HSI-method equivalence oracle.
newtype HSIMethod = HSIMethod
    {config :: WMethodConfig}
    deriving (Show, Eq)

-- | Constructor for a 'HSIMethod' value. (Depth must be non-negative.)
mkHSIMethod :: WMethodConfig -> Either String HSIMethod
mkHSIMethod cfg
    | 0 <= wmDepth cfg = Right (HSIMethod cfg)
    | otherwise = Left ("Must be 0 <= wmDepth but got " ++ show cfg)

-- | The HSI-Method is a complete test suite, similar to the W-method.
instance EquivalenceOracle HSIMethod where
    testSuite hsi aut =
        let
            -- covers the states and transitions
            stateCover = computePrefixes (wmDepth . config $ hsi) aut
            (p, st) = splittingTreeMealy aut
            si = stateIdentifierFor p st
            suite = [(reverse px) <> sx | (s, ps) <- Map.toList stateCover, px <- Set.toList ps, sx <- si s]
         in
            (hsi, suite)

{- | Computes the state cover and returns a data structure which relates
the state and the access sequence. This is needed, because the HSI method
uses local state identifiers (meaning that the suffix depends on the state).
-}
computePrefixes :: (Automaton aut s i o, FiniteOrd i, FiniteOrd s) => Int -> aut s i o -> Map.Map s (Set.Set [i])
computePrefixes extraStates aut = stateCover
  where
    alphabet = [minBound .. maxBound]
    delta s i = fst $ transitions aut Map.! (s, i)

    -- we keep the sequences in reverse order, because we want to prepend
    -- for extra states. Slightly inconvenient here. Maybe should use @Seq@?
    spanningTree = Map.map (Set.singleton . reverse) $ accessSequences aut
    stateCover = nTimes (extraStates + 1) extendStateCover spanningTree

    nTimes 0 _ = id
    nTimes 1 f = f
    nTimes n f = f . nTimes (n - 1) f

    -- A set data structure is used to avoid adding prefixes which are already
    -- visited. This is done per state, as this will result in smaller sets.
    extendStateCover m =
        let moreCover = [(delta s a, Set.singleton (a : px)) | (s, pxs) <- Map.toList m, px <- Set.toList pxs, a <- alphabet]
         in foldr (uncurry (Map.insertWith Set.union)) m moreCover

{- | Computes the state characteriser. In this case it is a set of suffixes
for each state. It is computed from a "splitting tree". The set of
suffixes is so-called "harmonised".

The words returned are distinct and in decreasing order.
-}
stateIdentifierFor :: (Ord s) => Partition s -> SplittingTree s i o -> s -> [[i]]
stateIdentifierFor p st s = go firstNode
  where
    firstNode = fst <$> (blockParent st) Map.!? ((getPartition p) Map.! s)
    getParent n = fst <$> (innerParent st) Map.!? n
    go Nothing = []
    go (Just n) = ((label st) Map.! n) : go (getParent n)

-- Underlying algorithms

-- | A `Block` is a unique identifier for a set of elements.
newtype Block = Block Int
    deriving (Eq, Ord, Show, Enum, Num) via Int

{- | A `Partition` is represented by a finite map of type @s -> `Block`@. Two
elements mapped to the same block are equivalent. Note that a permutation
of the blocks will not change the partition, but it does change the
underlying representation. That is why there is no `Eq` instance.
-}
newtype Partition s = Partition
    {getPartition :: Map.Map s Block}
    deriving (Show)

-- In the splitting tree, we record the splits we have made during partition
-- refinement. The leafs correspond to the blocks in the partition, and the
-- other nodes will be inner nodes. An inner node is just a number, the
-- associated information is kept in the SplittingTree type.
newtype InnerNode = Node Int
    deriving (Eq, Ord, Read, Show, Enum) via Int

-- Note that this type of tree is given by the "parent relation", so it is not
-- inductively defined. (And we don't need that for partition refinement.)
data SplittingTree s i o = SplittingTree
    { label :: Map.Map InnerNode [i]
    {- ^ The separating word for this node. We use a lazy list for this, because
    sharing is important here.
    -}
    , innerParent :: Map.Map InnerNode (InnerNode, o)
    -- ^ Tree structure. The node without parent is the root.
    , blockParent :: Map.Map Block (InnerNode, o)
    -- ^ Tree structure of the leaves.
    , size :: Map.Map Block Int
    -- ^ Size of each block of the partition
    }
    deriving (Show)

-- Add size, and perhaps some info about the missing subblock
data Splitter s i o = Splitter
    { split :: Map.Map o [s]
    , leftOut :: o
    , witness :: [i]
    }
    deriving (Show)

-- The data structure used during partition refinement.
data PRState s i o = PRState
    { partition :: Partition s
    , nextBlockId :: Block
    , splittingTree :: SplittingTree s i o
    , nextNodeId :: InnerNode
    }
    deriving (Show)

updatePartition :: (MonadState (PRState s i o) m, Ord s) => s -> Block -> m ()
updatePartition s b = modify' foo
  where
    foo prs = prs{partition = coerce (Map.insert s b) (partition prs)}

updateSize :: (MonadState (PRState s i o) m) => Block -> Int -> m Int
updateSize b n =
    modify' (\prs -> prs{splittingTree = (splittingTree prs){size = Map.insert b n (size (splittingTree prs))}})
        >> return n

genNextBlockId :: (MonadState (PRState s i o) m) => m Block
genNextBlockId = do
    idx <- gets nextBlockId
    modify' (\prs -> prs{nextBlockId = succ (nextBlockId prs)})
    return idx

updateParent :: (MonadState (PRState s i o) m) => Either Block InnerNode -> InnerNode -> o -> m ()
updateParent (Left block) target output = modify' foo
  where
    foo prs = prs{splittingTree = (splittingTree prs){blockParent = Map.insert block (target, output) (blockParent (splittingTree prs))}}
updateParent (Right node) target output = modify' foo
  where
    foo prs = prs{splittingTree = (splittingTree prs){innerParent = Map.insert node (target, output) (innerParent (splittingTree prs))}}

updateLabel :: (MonadState (PRState s i o) m) => InnerNode -> [i] -> m ()
updateLabel node w = modify' (\prs -> prs{splittingTree = (splittingTree prs){label = Map.insert node w (label (splittingTree prs))}})

genNextNodeId :: (MonadState (PRState s i o) m) => m InnerNode
genNextNodeId = do
    idx <- gets nextNodeId
    modify' (\prs -> prs{nextNodeId = succ (nextNodeId prs)})
    return idx

-- ** Main algorithm

refineWithSplitter :: (MonadState (PRState s i o) m, Ord o, Ord s) => i -> (s -> [s]) -> Splitter s i o -> m [Splitter s i o]
refineWithSplitter action rev splitter = do
    currentPartition <- gets (getPartition . partition)
    currentSplittingTree <- gets splittingTree

    let
        -- For each block in the splitter, we get its predecessors.
        predecessors = Map.map (concatMap rev) (split splitter)

        -- For each block that we found, we are going to create temporary children.
        -- Only when the splitter actually splits the subblock, we change the
        -- partition. We work on list here, because we are going to re-order
        -- the data anyways.
        tempChildsList = [(b, [(o, [s])]) | (o, ls) <- Map.toList predecessors, s <- ls, let b = currentPartition Map.! s]

        -- We need it sorted on the block and the output
        tempChildsMaps = Map.map (Map.fromListWith (++)) . Map.fromListWith (++) $ tempChildsList

        -- Now we need to check the 3-way split:
        -- \* Some blocks have no states which occured, these don't appear.
        -- \* Some blocks have all states move to a single subblock, this is not a
        --   proper split and should be removed.
        -- \* Some blocks have different outputs (a proper split) or states which
        --   moved and states which didn't.
        properSplit b os
            | Map.null os = error "Should not happen"
            | Map.size os >= 2 = True
            | length (head (Map.elems os)) == size currentSplittingTree Map.! b = False
            | otherwise = True

        -- We keep the proper splits only
        tempChildsMaps2 = Map.filterWithKey properSplit tempChildsMaps

        -- Now we can assign new blocks to the newly split states.
        updateSubBlock nNIdx o ls = do
            -- Create a new sub-block
            nBIdx <- genNextBlockId
            -- Set all states to that id
            mapM_ (`updatePartition` nBIdx) ls
            -- And update the tree
            updateParent (Left nBIdx) nNIdx o
            n <- updateSize nBIdx (length ls)
            return (n, ls)

        updateBlock b children = do
            -- Create a new inner node
            nNIdx <- genNextNodeId
            -- Update all sub-blocks
            sizesAndSubblocks <- Map.traverseWithKey (updateSubBlock nNIdx) children

            -- There may be states remaining in b (because we process the smaller
            -- halves). So we need to update its size.
            -- TODO: Do we need to remove b if it is empty?
            let oldSize = size currentSplittingTree Map.! b
                missingSize = oldSize - sum (Map.map fst sizesAndSubblocks)
            _ <- updateSize b missingSize

            -- Also update the "missing block". This means b becomes a child of nNIdx
            -- and nNIdx a child of the current parent of b.
            -- And we update the witness by prepending the action
            let (currentParent, op) = blockParent currentSplittingTree Map.! b
                newWitness = action : (witness splitter)
            updateParent (Right nNIdx) currentParent op
            updateParent (Left b) nNIdx (leftOut splitter)
            updateLabel nNIdx newWitness

            -- Lastly, we make the new splitter. We cannot properly remove the
            -- largest subblock, as we would have to look up its states. I'm not
            -- sure it's worth the effort, so we only do it when we can remove a
            -- subblock.
            if missingSize == 0
                then
                    let (o1, _, smaller) = extractLargest sizesAndSubblocks
                     in return
                            Splitter
                                { split = Map.map snd smaller
                                , leftOut = o1
                                , witness = newWitness
                                }
                else
                    return
                        Splitter
                            { split = Map.map snd sizesAndSubblocks
                            , leftOut = leftOut splitter
                            , witness = newWitness
                            }

    Map.elems <$> Map.traverseWithKey updateBlock tempChildsMaps2

refineWithOutput :: (MonadState (PRState s i o) m, Ord o, Ord s) => [i] -> (s -> o) -> m [Splitter s i o]
refineWithOutput firstWitness out = do
    currentPartition <- getPartition <$> gets partition
    currentSplittingTree <- gets splittingTree

    let
        -- Compute all outputs and (existing blocks)
        tempChildsList = [(b, [(o, [s])]) | (s, b) <- Map.toList currentPartition, let o = out s]

        -- Then sort them on blocks and outputs
        tempChildsMaps = Map.map (Map.fromListWith (++)) . Map.fromListWith (++) $ tempChildsList

        -- Only consider actual splits
        tempChildsMaps2 = Map.filter (\children -> Map.size children >= 2) tempChildsMaps

        updateStates nNIdx o (lsSize, ls) = do
            -- Create a new sub-block
            nBIdx <- genNextBlockId
            -- Set all states to that id
            mapM_ (`updatePartition` nBIdx) ls
            -- And update the tree
            updateParent (Left nBIdx) nNIdx o
            _ <- updateSize nBIdx lsSize
            return ()

        updateBlock b children = do
            -- We skip the biggest part, and don't update the blocks.
            let (o1, biggestSize, smaller) = extractLargest (Map.map (\ls -> (length ls, ls)) children)

            -- For the remaining blocks, we update the partition
            nNIdx <- genNextNodeId
            _ <- Map.traverseWithKey (updateStates nNIdx) smaller

            -- If we are doing the very first split, the nNIdx node does not have a
            -- parent. So we don't have to do updates. Now nNIdx will be the root.
            case Map.lookup b (blockParent currentSplittingTree) of
                Nothing -> return ()
                Just (currentParent, op) -> updateParent (Right nNIdx) currentParent op

            updateLabel nNIdx firstWitness

            -- Remember to update the tree structure for the biggest (skipped) block
            updateParent (Left b) nNIdx o1
            _ <- updateSize b biggestSize

            -- Return the splitter, not that we already skipped the larger part.
            return
                Splitter
                    { split = Map.map snd smaller
                    , leftOut = o1
                    , witness = firstWitness
                    }

    Map.elems <$> Map.traverseWithKey updateBlock tempChildsMaps2

extractLargest :: (Ord o) => Map.Map o (Int, [s]) -> (o, Int, Map.Map o (Int, [s]))
extractLargest m =
    let initial = Max (Arg 0 (error "empty map"))
        Max (Arg bs o) = Map.foldrWithKey (\o0 (s, _) acc -> Max (Arg s o0) <> acc) initial m
    in (o, bs, Map.delete o m)

initialPRState :: (Ord s) => [s] -> PRState s i o
initialPRState ls =
    PRState
        { partition = Partition . Map.fromList $ [(s, Block 0) | s <- ls]
        , nextBlockId = Block 1
        , splittingTree =
            SplittingTree
                { label = Map.empty
                , innerParent = Map.empty
                , blockParent = Map.empty
                , size = Map.singleton (Block 0) (length ls)
                }
        , nextNodeId = Node 0
        }

refineWithAllOutputs :: (MonadState (PRState s i o) m, Ord o, Ord s) => [(i, s -> o)] -> m [Splitter s i o]
refineWithAllOutputs ls = concat <$> traverse (uncurry (refineWithOutput . pure)) ls

refineWithSplitterAllInputs :: (MonadState (PRState s i o) m, Ord o, Ord s) => [(i, s -> [s])] -> Splitter s i o -> m [Splitter s i o]
refineWithSplitterAllInputs ls splitter = concat <$> traverse (\(i, rev) -> refineWithSplitter i rev splitter) ls

-- ** Usage

{- | Runs the partition refinement algorithm on an automaton. It uses state,
it could be generalised so that mutations to the queue can be made.
This could be useful for a randomised algorithm.
-}
refine :: (MonadState (PRState s i o) m, Ord o, Ord s) => [(i, s -> o)] -> [(i, s -> [s])] -> m (Partition s, SplittingTree s i o)
refine outputs transitionsReverse = do
    initialQueue <- refineWithAllOutputs outputs

    let
        loop [] = return ()
        loop (splitter : splitters) = do
            newQueue <- refineWithSplitterAllInputs transitionsReverse splitter
            loop (splitters <> newQueue)

    loop initialQueue
    prState <- get
    pure (partition prState, splittingTree prState)

{- | Computes the partition which corresponds to the bisimulation equivalence
relation. And at the same time computes a splitting tree, these contain
the witnesses of in-equivalence. This can be used as state identifier.

Currently, it is only used in the HSI-method, but it can also be used for
the W- and Wp-methods. As such the types @Partition@ and @SplittingTree@
are not (yet) exported.
-}
splittingTreeMealy :: (Automaton aut s i o, Finite i, FiniteOrd s, Ord o) => aut s i o -> (Partition s, SplittingTree s i o)
splittingTreeMealy aut =
    let alphabet = [minBound .. maxBound]
        delta s i = transitions aut Map.! (s, i)
        stateOutputs = [(i, \s -> snd (delta s i)) | i <- alphabet]

        reverseTransitionMaps i = Map.fromListWith (++) [(t, [s]) | s <- Set.toList (states aut), let t = fst (delta s i)]
        reverseFuns = [(i, fun) | i <- alphabet, let m = reverseTransitionMaps i, let fun s = Map.findWithDefault [] s m]
     in evalState (refine stateOutputs reverseFuns) (initialPRState (Set.toList (states aut)))

{- Notes on performance:
~~~~~~~~~~~~~~~~~~~~~~~~

- The above algorithm mimics the "process the smaller half" algorithm by
  Hopcroft. However, this requires a slightly more sophisticated data
  structure (sometimes called a /refinable partition/). This introduces a
  second indirection, and is a bit more bookkeeping. Instead of processing
  the smaller half, we process *a* half (not necessarily the smallest). When
  lucky, this could be the smallest, and we get the O(n log n) bound. But
  when unlucky, we get the O(n^2) bound.

- Usually these algorithms are implemented using vectors. This would require
  the mealy machine to be encoded with integers. This is possible and would
  make the algorithm run faster. However, I like to have actual state names,
  actual outputs and inputs. This makes it easier to debug and less
  error-prone. (For instance, it is impossible to mix up the types.)

- Some small experiments indicated that enabling the `Strict` language
  extension has a positive effect. So it might be a good idea to
  enable that to (some parts) of the algorithm. It is left disabled, as
  we might use laziness somewhere?

-}

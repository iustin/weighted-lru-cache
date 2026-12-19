{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.DeepSeq (rnf)
import Control.Exception
  ( ErrorCall (..)
  , evaluate
  , try
#if MIN_VERSION_base(4,20,0)
  , SomeException
  , displayException
  , fromException
  , someExceptionContext
#endif
  )
#if MIN_VERSION_base(4,20,0)
import Control.Exception.Context (displayExceptionContext)
#endif
import Data.Cache.WeightedLRU (Inserted (..), Oversized (..), Weight, WeightedLRU)
import qualified Data.Cache.WeightedLRU as LRU
import qualified Data.Cache.WeightedLRU.Internal as Internal
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import ReadmeExamples (runReadmeExamples)
import Test.QuickCheck
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Data.Cache.WeightedLRU"
    [ modelProperties
    , exportAndInstanceProperties
    , edgeCaseUnitTests
    , lazinessUnitTests
    , errorAndCallStackUnitTests
    , tickRenumberingUnitTests
    , readmeExamplesUnitTests
    ]

--------------------------------------------------------------------------------
-- Reference model
--------------------------------------------------------------------------------

-- | Plain list model of the cache: entries are stored most recently used first
-- and total weights are summed as 'Integer' so the model never overflows.
data Model k v = Model
  { mOversized :: Oversized
  , mLimit     :: Weight
  , mEntries   :: [(k, Weight, v)]
  }
  deriving (Eq, Show)

mEmpty :: Oversized -> Weight -> Model k v
mEmpty pol lim = Model pol lim []

mTotal :: Model k v -> Integer
mTotal = sum . map (\(_, w, _) -> toInteger w) . mEntries

mRemoveKey :: Eq k => k -> [(k, Weight, v)] -> (Maybe (Weight, v), [(k, Weight, v)])
mRemoveKey _ [] = (Nothing, [])
mRemoveKey k (e@(ek, ew, ev) : rest)
  | ek == k   = (Just (ew, ev), rest)
  | otherwise = let (found, rest') = mRemoveKey k rest in (found, e : rest')

-- | Drop entries from the end (oldest first) while the Integer sum exceeds
-- @lim@ (and, under 'KeepAlone', while more than one entry remains).
mEvict :: Oversized -> Weight -> [(k, Weight, v)] -> ([(k, Weight, v)], [(k, Weight, v)])
mEvict pol lim entries = go [] (reverse entries) (sumWeights entries) (length entries)
  where
    sumWeights = sum . map (\(_, w, _) -> toInteger w)
    limI = toInteger lim

    go ev revEntries tot len
      | tot <= limI = (reverse ev, reverse revEntries)
      | KeepAlone <- pol, len <= 1 = (reverse ev, reverse revEntries)
      | otherwise = case revEntries of
          [] -> (reverse ev, [])
          e@(_, w, _) : rest ->
            go (e : ev) rest (tot - toInteger w) (len - 1)

mInsertView :: Eq k => k -> Weight -> v -> Model k v -> (Inserted k v, Model k v)
mInsertView k w v m =
  let (mRepl, withoutK) = mRemoveKey k (mEntries m)
  in case mOversized m of
       Refuse | w > mLimit m ->
         (Inserted mRepl [] False, m { mEntries = withoutK })
       _ ->
         let (ev, kept) = mEvict (mOversized m) (mLimit m) ((k, w, v) : withoutK)
         in (Inserted mRepl ev True, m { mEntries = kept })

mLookup :: Eq k => k -> Model k v -> Maybe (v, Model k v)
mLookup k m = case mRemoveKey k (mEntries m) of
  (Nothing, _) -> Nothing
  (Just (w, v), rest) -> Just (v, m { mEntries = (k, w, v) : rest })

mPeek :: Eq k => k -> Model k v -> Maybe v
mPeek k m = fmap snd (fst (mRemoveKey k (mEntries m)))

mMember :: Eq k => k -> Model k v -> Bool
mMember k m = isJust (mPeek k m)

mDeleteView :: Eq k => k -> Model k v -> Maybe ((Weight, v), Model k v)
mDeleteView k m = case mRemoveKey k (mEntries m) of
  (Nothing, _) -> Nothing
  (Just r, rest) -> Just (r, m { mEntries = rest })

mPop :: Model k v -> Maybe ((k, Weight, v), Model k v)
mPop m = case reverse (mEntries m) of
  [] -> Nothing
  oldest : restRev -> Just (oldest, m { mEntries = reverse restRev })

mClear :: Model k v -> Model k v
mClear m = m { mEntries = [] }

mSetLimitView :: Weight -> Model k v -> ([(k, Weight, v)], Model k v)
mSetLimitView newLim m =
  let (ev, kept) = mEvict (mOversized m) newLim (mEntries m)
  in (ev, m { mLimit = newLim, mEntries = kept })

--------------------------------------------------------------------------------
-- Operations, generators, and shrinkers
--------------------------------------------------------------------------------

type Key = Int
type Val = Int

data Op
  = OpInsert Key Weight Val
  | OpLookup Key
  | OpPeek Key
  | OpMember Key
  | OpDelete Key
  | OpPop
  | OpClear
  | OpSetLimit Weight
  deriving (Eq, Show)

genOversized :: Gen Oversized
genOversized = elements [Refuse, KeepAlone]

shrinkWeight :: Weight -> [Weight]
shrinkWeight w = filter (>= 0) (shrink w)

shrinkOp :: Op -> [Op]
shrinkOp (OpInsert k w v) =
  [OpInsert k' w v | k' <- shrink k]
    ++ [OpInsert k w' v | w' <- shrinkWeight w]
    ++ [OpInsert k w v' | v' <- shrink v]
shrinkOp (OpLookup k) = OpLookup <$> shrink k
shrinkOp (OpPeek k) = OpPeek <$> shrink k
shrinkOp (OpMember k) = OpMember <$> shrink k
shrinkOp (OpDelete k) = OpDelete <$> shrink k
shrinkOp OpPop = []
shrinkOp OpClear = []
shrinkOp (OpSetLimit l) = OpSetLimit <$> shrinkWeight l

-- | General workload over a small key space (0..5) so keys collide often.
data GeneralScenario = GeneralScenario Oversized Weight [Op]
  deriving (Show)

instance Arbitrary GeneralScenario where
  arbitrary = do
    pol <- genOversized
    lim <- chooseInt (0, 30)
    ops <- listOf (genGeneralOp lim)
    pure (GeneralScenario pol lim ops)
    where
      genKey = chooseInt (0, 5)
      genVal = chooseInt (-50, 50)
      genWeight lim =
        frequency
          [ (2, pure 0)
          , (6, chooseInt (1, max 1 lim))
          , (2, chooseInt (lim + 1, lim + 15))
          ]
      genGeneralOp lim =
        frequency
          [ (8, OpInsert <$> genKey <*> genWeight lim <*> genVal)
          , (4, OpLookup <$> genKey)
          , (2, OpPeek <$> genKey)
          , (2, OpMember <$> genKey)
          , (2, OpDelete <$> genKey)
          , (2, pure OpPop)
          , (1, pure OpClear)
          , (2, OpSetLimit <$> chooseInt (0, 30))
          ]

  shrink (GeneralScenario pol lim ops) =
    [GeneralScenario pol lim ops' | ops' <- shrinkList shrinkOp ops]
      ++ [GeneralScenario pol lim' ops | lim' <- shrinkWeight lim]

-- | Boundary-biased workload: zero weights, weights equal to or straddling the
-- limit, limit 0, and limits/weights near maxBound :: Int (overflow cases).
data BoundaryScenario = BoundaryScenario Oversized Weight [Op]
  deriving (Show)

instance Arbitrary BoundaryScenario where
  arbitrary = do
    pol <- genOversized
    lim <- genBoundaryLimit
    ops <- listOf (genBoundaryOp lim)
    pure (BoundaryScenario pol lim ops)
    where
      genKey = chooseInt (0, 4)
      genVal = chooseInt (0, 100)
      halfMax = maxBound `div` 2
      genBoundaryLimit =
        oneof
          [ pure 0
          , pure 1
          , pure 2
          , pure 10
          , pure halfMax
          , pure (maxBound - 2)
          , pure (maxBound - 1)
          , pure maxBound
          ]
      genBoundaryWeight lim =
        elements $
          filter
            (>= 0)
            [ 0
            , 1
            , max 0 (lim - 1)
            , lim
            , if lim < maxBound then lim + 1 else maxBound
            , halfMax
            , halfMax + 1
            , maxBound - 1
            , maxBound
            ]
      genBoundaryOp lim =
        frequency
          [ (8, OpInsert <$> genKey <*> genBoundaryWeight lim <*> genVal)
          , (3, OpLookup <$> genKey)
          , (1, OpPeek <$> genKey)
          , (1, OpMember <$> genKey)
          , (2, OpDelete <$> genKey)
          , (2, pure OpPop)
          , (1, pure OpClear)
          , (3, OpSetLimit <$> genBoundaryLimit)
          ]

  shrink (BoundaryScenario pol lim ops) =
    [BoundaryScenario pol lim ops' | ops' <- shrinkList shrinkOp ops]
      ++ [BoundaryScenario pol lim' ops | lim' <- shrinkWeight lim]

-- | Scenario starting from a cache whose tick counter is positioned just below
-- maxBound :: Int64 so renumbering runs during inserts and lookups.
data RenumberScenario = RenumberScenario Oversized Weight Int64 [Op]
  deriving (Show)

instance Arbitrary RenumberScenario where
  arbitrary = do
    pol <- genOversized
    lim <- chooseInt (0, 20)
    offset <- chooseInteger (0, 4)
    let startTick = maxBound - fromIntegral offset
    n <- chooseInt (10, 40)
    ops <- vectorOf n (genOp lim)
    pure (RenumberScenario pol lim startTick ops)
    where
      genKey = chooseInt (0, 5)
      genVal = chooseInt (0, 100)
      genOp lim =
        frequency
          [ (6, OpInsert <$> genKey <*> chooseInt (0, lim + 3) <*> genVal)
          , (5, OpLookup <$> genKey)
          , (1, OpDelete <$> genKey)
          , (1, pure OpPop)
          , (1, OpSetLimit <$> chooseInt (0, 20))
          ]

  shrink (RenumberScenario pol lim startTick ops) =
    [RenumberScenario pol lim startTick ops' | ops' <- shrinkList shrinkOp ops]
      ++ [RenumberScenario pol lim' startTick ops | lim' <- shrinkWeight lim]

-- | Larger key space (0..100) and longer sequences to exercise deeper OrdPSQ
-- rotations and multi-entry renumbering rebuilds.
data LargerScenario = LargerScenario Oversized Weight [Op]
  deriving (Show)

instance Arbitrary LargerScenario where
  arbitrary = do
    pol <- genOversized
    lim <- chooseInt (20, 200)
    n <- chooseInt (50, 150)
    ops <- vectorOf n (genOp lim)
    pure (LargerScenario pol lim ops)
    where
      genKey = chooseInt (0, 100)
      genVal = chooseInt (0, 1000)
      genOp lim =
        frequency
          [ (8, OpInsert <$> genKey <*> chooseInt (0, 15) <*> genVal)
          , (4, OpLookup <$> genKey)
          , (1, OpDelete <$> genKey)
          , (1, pure OpPop)
          , (1, OpSetLimit <$> chooseInt (0, max 1 lim))
          ]

  shrink (LargerScenario pol lim ops) =
    [LargerScenario pol lim ops' | ops' <- shrinkList shrinkOp ops]
      ++ [LargerScenario pol lim' ops | lim' <- shrinkWeight lim]

--------------------------------------------------------------------------------
-- Step-by-step model execution & invariant checks
--------------------------------------------------------------------------------

checkState :: WeightedLRU Key Val -> Model Key Val -> Property
checkState c m =
  counterexample ("cache: " ++ show c ++ "\nmodel: " ++ show m) $
    conjoin
      [ counterexample "toList matches model" $
          LRU.toList c === mEntries m
      , counterexample "oversized matches model" $
          LRU.oversized c === mOversized m
      , counterexample "limit matches model" $
          LRU.limit c === mLimit m
      , counterexample "total matches sum of weights" $
          toInteger (LRU.total c) === mTotal m
      , counterexample "size matches length of toList" $
          LRU.size c === length (LRU.toList c)
      , counterexample "null agrees with size == 0" $
          LRU.null c === (LRU.size c == 0)
      , counterexample "policy invariant holds" $
          case LRU.oversized c of
            Refuse    -> LRU.total c <= LRU.limit c
            KeepAlone -> LRU.total c <= LRU.limit c || LRU.size c == 1
      , counterexample "fromList/toList round-trip (and Eq ignores tick)" $
          LRU.fromList (LRU.oversized c) (LRU.limit c) (LRU.toList c) === c
      ]

sameCacheState :: WeightedLRU Key Val -> WeightedLRU Key Val -> Property
sameCacheState c1 c2 =
  (LRU.oversized c1, LRU.limit c1, LRU.total c1, LRU.toList c1)
    === (LRU.oversized c2, LRU.limit c2, LRU.total c2, LRU.toList c2)

runOps :: WeightedLRU Key Val -> Model Key Val -> [Op] -> Property
runOps = go (0 :: Int)
  where
    go _ c m [] = checkState c m
    go step c m (op : rest) =
      let stepLabel = "after step " ++ show step ++ " (" ++ show op ++ ")"
      in case op of
           OpInsert k w v ->
             let (resC, c') = LRU.insertView k w v c
                 cDirect = LRU.insert k w v c
                 (resM, m') = mInsertView k w v m
             in counterexample stepLabel
                  ( (resC === resM)
                      .&&. counterexample "insert agrees with insertView" (sameCacheState cDirect c')
                      .&&. checkState c' m'
                  )
                  .&&. go (step + 1) c' m' rest

           OpLookup k ->
             let resC = LRU.lookup k c
                 resM = mLookup k m
             in case (resC, resM) of
                  (Nothing, Nothing) ->
                    counterexample stepLabel (checkState c m)
                      .&&. go (step + 1) c m rest
                  (Just (vC, c'), Just (vM, m')) ->
                    counterexample stepLabel ((vC === vM) .&&. checkState c' m')
                      .&&. go (step + 1) c' m' rest
                  _ ->
                    counterexample (stepLabel ++ ": lookup hit/miss mismatch") False

           OpPeek k ->
             counterexample stepLabel
               ( (LRU.peek k c === mPeek k m)
                   .&&. checkState c m
               )
               .&&. go (step + 1) c m rest

           OpMember k ->
             counterexample stepLabel
               ( (LRU.member k c === mMember k m)
                   .&&. checkState c m
               )
               .&&. go (step + 1) c m rest

           OpDelete k ->
             let resC = LRU.deleteView k c
                 cDirect = LRU.delete k c
                 resM = mDeleteView k m
             in case (resC, resM) of
                  (Nothing, Nothing) ->
                    counterexample stepLabel
                      ( counterexample "delete agrees with deleteView" (sameCacheState cDirect c)
                          .&&. checkState c m
                      )
                      .&&. go (step + 1) c m rest
                  (Just (wvC, c'), Just (wvM, m')) ->
                    counterexample stepLabel
                      ( (wvC === wvM)
                          .&&. counterexample "delete agrees with deleteView" (sameCacheState cDirect c')
                          .&&. checkState c' m'
                      )
                      .&&. go (step + 1) c' m' rest
                  _ ->
                    counterexample (stepLabel ++ ": deleteView hit/miss mismatch") False

           OpPop ->
             let resC = LRU.pop c
                 resM = mPop m
             in case (resC, resM) of
                  (Nothing, Nothing) ->
                    counterexample stepLabel (checkState c m)
                      .&&. go (step + 1) c m rest
                  (Just (eC, c'), Just (eM, m')) ->
                    counterexample stepLabel ((eC === eM) .&&. checkState c' m')
                      .&&. go (step + 1) c' m' rest
                  _ ->
                    counterexample (stepLabel ++ ": pop empty/non-empty mismatch") False

           OpClear ->
             let c' = LRU.clear c
                 m' = mClear m
             in counterexample stepLabel (checkState c' m')
                  .&&. go (step + 1) c' m' rest

           OpSetLimit newLim ->
             let (evC, c') = LRU.setLimitView newLim c
                 cDirect = LRU.setLimit newLim c
                 (evM, m') = mSetLimitView newLim m
             in counterexample stepLabel
                  ( (evC === evM)
                      .&&. counterexample "setLimit agrees with setLimitView" (sameCacheState cDirect c')
                      .&&. checkState c' m'
                  )
                  .&&. go (step + 1) c' m' rest

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

modelProperties :: TestTree
modelProperties =
  testGroup
    "Model-based properties"
    [ testProperty "general random operations match model" $
        \(GeneralScenario pol lim ops) ->
          runOps (LRU.empty pol lim) (mEmpty pol lim) ops
    , testProperty "boundary & overflow operations match model" $
        \(BoundaryScenario pol lim ops) ->
          runOps (LRU.empty pol lim) (mEmpty pol lim) ops
    , testProperty "operations crossing Int64 maxBound tick match model" $
        \(RenumberScenario pol lim startTick ops) ->
          let c0 = Internal.withTick startTick (LRU.empty pol lim)
          in runOps c0 (mEmpty pol lim) ops
    , testProperty "larger key-space operations match model (including renumbering)" $
        \(LargerScenario pol lim ops) ->
          let (initOps, restOps) = splitAt 30 ops
              cInit = foldl applyOp (LRU.empty pol lim) initOps
              mInit = foldl applyModelOp (mEmpty pol lim) initOps
              cShifted = Internal.withTick (maxBound - 2) cInit
          in runOps cShifted mInit restOps
    ]
  where
    applyOp c (OpInsert k w v) = LRU.insert k w v c
    applyOp c (OpLookup k)     = maybe c snd (LRU.lookup k c)
    applyOp c (OpPeek _)       = c
    applyOp c (OpMember _)     = c
    applyOp c (OpDelete k)     = LRU.delete k c
    applyOp c OpPop            = maybe c snd (LRU.pop c)
    applyOp c OpClear          = LRU.clear c
    applyOp c (OpSetLimit l)   = LRU.setLimit l c

    applyModelOp m (OpInsert k w v) = snd (mInsertView k w v m)
    applyModelOp m (OpLookup k)     = maybe m snd (mLookup k m)
    applyModelOp m (OpPeek _)       = m
    applyModelOp m (OpMember _)     = m
    applyModelOp m (OpDelete k)     = maybe m snd (mDeleteView k m)
    applyModelOp m OpPop            = maybe m snd (mPop m)
    applyModelOp m OpClear          = mClear m
    applyModelOp m (OpSetLimit l)   = snd (mSetLimitView l m)

{-# ANN exportAndInstanceProperties ("HLint: ignore Functor law" :: String) #-}
exportAndInstanceProperties :: TestTree
exportAndInstanceProperties =
  testGroup
    "Exports and instances"
    [ testProperty "fromList matches foldr insert" $
        forAll genOversized $ \pol ->
          forAll (chooseInt (0, 20)) $ \lim ->
            forAll (listOf ((,,) <$> chooseInt (0, 5) <*> chooseInt (0, 25) <*> chooseInt (-10, 10))) $ \xs ->
              let c1 = LRU.fromList pol lim xs
                  c2 = foldr (\(k, w, v) -> LRU.insert k w v) (LRU.empty pol lim) xs
              in c1 === c2
    , testProperty "fmap maps values and preserves weights, order, limit, policy" $
        \(GeneralScenario pol lim ops) (Fun _ (f :: Val -> Int)) ->
          let c = applyOps (LRU.empty pol lim) ops
              mapped = fmap f c
          in conjoin
               [ LRU.oversized mapped === LRU.oversized c
               , LRU.limit mapped === LRU.limit c
               , LRU.total mapped === LRU.total c
               , LRU.size mapped === LRU.size c
               , LRU.toList mapped === [(k, w, f v) | (k, w, v) <- LRU.toList c]
               ]
    , testProperty "Show formats as fromList expression" $
        \(GeneralScenario pol lim ops) ->
          let c = applyOps (LRU.empty pol lim) ops
              expected =
                "fromList " ++ show pol ++ " " ++ show (LRU.limit c) ++ " " ++ show (LRU.toList c)
          in show c === expected
               .&&. show (Just c) === "Just (" ++ expected ++ ")"
    , testProperty "Eq ignores internal tick counter" $
        \(GeneralScenario pol lim ops) ->
          let c = applyOps (LRU.empty pol lim) ops
              shifted = Internal.withTick (maxBound - 10) c
          in shifted === c
    , testProperty "Eq agrees with (oversized, limit, toList) on arbitrary pairs" $
        \(GeneralScenario p1 l1 ops1) (GeneralScenario p2 l2 ops2) ->
          let c1 = applyOps (LRU.empty p1 l1) ops1
              c2 = applyOps (LRU.empty p2 l2) ops2
              obs c = (LRU.oversized c, LRU.limit c, LRU.toList c)
          in (c1 == c2) === (obs c1 == obs c2)
    , testProperty "Functor laws hold for WeightedLRU and Inserted" $
        \(GeneralScenario pol lim ops) (Fun _ (f :: Int -> Int)) (Fun _ (g :: Val -> Int)) ->
          let c = applyOps (LRU.empty pol lim) ops
              (ins, _) = LRU.insertView 0 1 7 c
          in conjoin
               [ fmap id c === c
               , fmap (f . g) c === fmap f (fmap g c)
               , (99 <$ c) === fmap (const (99 :: Int)) c
               , fmap id ins === ins
               , fmap (f . g) ins === fmap f (fmap g ins)
               ]
    ]
  where
    applyOps = foldl step
    step c (OpInsert k w v) = LRU.insert k w v c
    step c (OpLookup k) = maybe c snd (LRU.lookup k c)
    step c (OpPeek _) = c
    step c (OpMember _) = c
    step c (OpDelete k) = LRU.delete k c
    step c OpPop = maybe c snd (LRU.pop c)
    step c OpClear = LRU.clear c
    step c (OpSetLimit l) = LRU.setLimit l c

--------------------------------------------------------------------------------
-- Unit tests: edge cases, laziness, errors/HasCallStack, renumbering
--------------------------------------------------------------------------------

edgeCaseUnitTests :: TestTree
edgeCaseUnitTests =
  testGroup
    "Edge cases"
    [ testCase "limit 0 with Refuse keeps only zero-weight entries and removes stale on refused update" $ do
        let c0 = LRU.empty Refuse 0 :: WeightedLRU Int String
            (r1, c1) = LRU.insertView 1 0 "z1" c0
            (r2, c2) = LRU.insertView 2 0 "z2" c1
            (r3, c3) = LRU.insertView 1 5 "big" c2
        assertEqual "insert z1" (Inserted Nothing [] True) r1
        assertEqual "insert z2" (Inserted Nothing [] True) r2
        assertEqual "refused update removes stale key 1" (Inserted (Just (0, "z1")) [] False) r3
        assertEqual "remaining entries" [(2, 0, "z2")] (LRU.toList c3)
        assertEqual "total" 0 (LRU.total c3)

    , testCase "limit 0 with KeepAlone holds either one positive or any number of zeros" $ do
        let c0 = LRU.empty KeepAlone 0 :: WeightedLRU Int String
            c1 = LRU.insert 2 0 "z2" (LRU.insert 1 0 "z1" c0)
            (rPos, c2) = LRU.insertView 3 5 "pos" c1
            (rZero, c3) = LRU.insertView 4 0 "z4" c2
        assertEqual "positive evicts all zeros oldest-first" (Inserted Nothing [(1, 0, "z1"), (2, 0, "z2")] True) rPos
        assertEqual "only positive remains" [(3, 5, "pos")] (LRU.toList c2)
        assertEqual "zero evicts oversized positive" (Inserted Nothing [(3, 5, "pos")] True) rZero
        assertEqual "only zero remains" [(4, 0, "z4")] (LRU.toList c3)

    , testCase "setLimit 0 with Refuse keeps zero-weight entries newer than the last positive entry" $ do
        let c0 = LRU.fromList Refuse 10 [(3, 0, "z3"), (2, 5, "p2"), (1, 0, "z1")] :: WeightedLRU Int String
            (ev, c1) = LRU.setLimitView 0 c0
        assertEqual "evicted oldest first" [(1, 0, "z1"), (2, 5, "p2")] ev
        assertEqual "z3 survives" [(3, 0, "z3")] (LRU.toList c1)

    , testCase "KeepAlone oversized re-insert reports replaced, never also evicted" $ do
        let c0 = LRU.fromList KeepAlone 10 [(3, 3, "c"), (2, 3, "b"), (1, 3, "a")] :: WeightedLRU Int String
            (res, c1) = LRU.insertView 2 50 "b-big" c0
        assertEqual "replaced is key 2, evicted are 1 then 3" (Inserted (Just (3, "b")) [(1, 3, "a"), (3, 3, "c")] True) res
        assertEqual "only key 2 remains" [(2, 50, "b-big")] (LRU.toList c1)
        assertEqual "total is 50" 50 (LRU.total c1)

    , testCase "overflow-free arithmetic near maxBound :: Int" $ do
        let c0 = LRU.insert (1 :: Int) (maxBound - 1) "a" (LRU.empty Refuse maxBound)
            (res, c1) = LRU.insertView 2 2 "b" c0
        assertEqual "evicts key 1 without overflowing" (Inserted Nothing [(1, maxBound - 1, "a")] True) res
        assertEqual "only key 2 remains" [(2, 2, "b")] (LRU.toList c1)

        let k0 = LRU.insert (1 :: Int) maxBound "huge" (LRU.empty KeepAlone 10)
            (kRes, k1) = LRU.insertView 2 0 "zero" k0
        assertEqual "zero evicts maxBound under KeepAlone without overflow" (Inserted Nothing [(1, maxBound, "huge")] True) kRes
        assertEqual "only key 2 remains" [(2, 0, "zero")] (LRU.toList k1)

    , testCase "Eq distinguishes differences in policy, limit, value, weight, and recency order" $ do
        let base = LRU.fromList Refuse 10 [(2 :: Int, 3, "b"), (1, 2, "a")]
        assertBool "different policy" (base /= LRU.fromList KeepAlone 10 [(2, 3, "b"), (1, 2, "a")])
        assertBool "different limit" (base /= LRU.fromList Refuse 20 [(2, 3, "b"), (1, 2, "a")])
        assertBool "different value" (base /= LRU.fromList Refuse 10 [(2, 3, "x"), (1, 2, "a")])
        assertBool "different weight" (base /= LRU.fromList Refuse 10 [(2, 4, "b"), (1, 2, "a")])
        assertBool "different LRU order" (base /= LRU.fromList Refuse 10 [(1, 2, "a"), (2, 3, "b")])

    , testCase "NFData forces cached values and Inserted/Oversized" $ do
        let cOk = LRU.fromList Refuse 10 [(1 :: Int, 2, "ok")]
            (insOk, _) = LRU.insertView 2 3 "ok2" cOk
        evaluate (rnf Refuse)
        evaluate (rnf KeepAlone)
        evaluate (rnf cOk)
        evaluate (rnf insOk)
        let cBoom = LRU.insert (1 :: Int) 2 (error "boom" :: String) (LRU.empty Refuse 10)
        assertThrowsErrorCall "rnf forces lazy value" (evaluate (rnf cBoom))
    ]

lazinessUnitTests :: TestTree
lazinessUnitTests =
  testGroup
    "Laziness"
    [ testCase "inserting, inspecting views, mapping, and evicting undefined values does not throw" $ do
        let boom :: Int
            boom = error "value was forced"
            c0 = LRU.empty Refuse 10 :: WeightedLRU Int Int
            c1 = LRU.insert 1 6 boom c0
            (ins2, c2) = LRU.insertView 2 6 boom c1
            (ev3, c3) = LRU.setLimitView 5 c2
            c4 = LRU.setLimit 10 (LRU.insert 3 5 boom c3)
            c4' = LRU.insert 4 4 boom c4
        assertBool "insertView stored" (stored ins2)
        assertEqual "insertView evicted key/weight" [(1, 6)] [(k, w) | (k, w, _) <- evicted ins2]
        assertEqual "setLimitView evicted key/weight" [(2, 6)] [(k, w) | (k, w, _) <- ev3]
        assertBool "peek hit without forcing v" (isJust (LRU.peek 3 c4'))
        assertEqual "toList keys/weights" [(4, 4), (3, 5)] [(k, w) | (k, w, _) <- LRU.toList c4']
        c5 <- case LRU.lookup 3 (Internal.withTick maxBound c4') of
          Nothing     -> assertFailure "expected lookup hit at maxBound"
          Just (_, c) -> pure c
        let c6 = fmap (\_ -> error "fmap forced value" :: Int) c5
            c7 = boom <$ c6
        c8 <- case LRU.deleteView 4 c7 of
          Nothing           -> assertFailure "expected deleteView hit"
          Just ((w, _), c') -> assertEqual "deleted weight" 4 w >> pure c'
        c9 <- case LRU.pop c8 of
          Nothing              -> assertFailure "expected pop hit"
          Just ((k, w, _), c') -> assertEqual "popped key/weight" (3, 5) (k, w) >> pure c'
        assertEqual "final cache is empty" 0 (LRU.size c9)
        assertEqual "final total is 0" 0 (LRU.total c9)

    , testCase "KeepAlone, Refuse replacement, and fromList do not force values" $ do
        let boom :: Int
            boom = error "value was forced"
            c0 = LRU.fromList KeepAlone 10 [(2, 5, boom), (1, 5, boom), (1, 2, boom)] :: WeightedLRU Int Int
            (insK, c1) = LRU.insertView 2 20 boom c0
        assertEqual "KeepAlone stored" True (stored insK)
        assertEqual "KeepAlone replaced weight" (Just 5) (fst <$> replaced insK)
        assertEqual "KeepAlone evicted key/weight" [(1, 5)] [(k, w) | (k, w, _) <- evicted insK]
        assertEqual "KeepAlone size" 1 (LRU.size c1)

        let r0 = LRU.fromList Refuse 10 [(1, 4, boom), (2, 15, boom)] :: WeightedLRU Int Int
            (insR, r1) = LRU.insertView 1 20 boom r0
            r2 = LRU.delete 1 r0
        assertEqual "Refuse stored" False (stored insR)
        assertEqual "Refuse replaced weight" (Just 4) (fst <$> replaced insR)
        assertEqual "Refuse evicted empty" 0 (length (evicted insR))
        assertEqual "Refuse empty after refused replace" 0 (LRU.size r1)
        assertEqual "delete does not force value" 0 (LRU.size r2)
    ]

errorAndCallStackUnitTests :: TestTree
errorAndCallStackUnitTests =
  testGroup
    "Negative weights and limits throw ErrorCall with HasCallStack"
    [ testCase "empty negative limit" callEmptyNeg
    , testCase "fromList negative limit" callFromListNegLimit
    , testCase "fromList negative weight names fromList" callFromListNegWeight
    , testCase "insert negative weight" callInsertNeg
    , testCase "insertView negative weight" callInsertViewNeg
    , testCase "setLimit negative limit" callSetLimitNeg
    , testCase "setLimitView negative limit" callSetLimitViewNeg
    , testCase "withTick rejects negative tick and tick < size" callWithTickInvalid
    ]
  where
    baseCache :: WeightedLRU Int Int
    baseCache = LRU.empty Refuse 10

    callEmptyNeg =
      assertThrowsWithCaller "callEmptyNeg" "empty" $
        evaluate (LRU.empty Refuse (-1) :: WeightedLRU Int Int)

    callFromListNegLimit =
      assertThrowsWithCaller "callFromListNegLimit" "fromList" $
        evaluate (LRU.fromList Refuse (-1) [] :: WeightedLRU Int Int)

    callFromListNegWeight =
      assertThrowsWithCaller "callFromListNegWeight" "fromList" $
        evaluate (LRU.fromList Refuse 10 [(1 :: Int, -1, 42 :: Int)])

    callInsertNeg =
      assertThrowsWithCaller "callInsertNeg" "insert" $
        evaluate (LRU.insert 1 (-1) 42 baseCache)

    callInsertViewNeg =
      assertThrowsWithCaller "callInsertViewNeg" "insertView" $
        evaluate (LRU.insertView 1 (-1) 42 baseCache)

    callSetLimitNeg =
      assertThrowsWithCaller "callSetLimitNeg" "setLimit" $
        evaluate (LRU.setLimit (-1) baseCache)

    callSetLimitViewNeg =
      assertThrowsWithCaller "callSetLimitViewNeg" "setLimitView" $
        evaluate (LRU.setLimitView (-1) baseCache)

    callWithTickInvalid = do
      let c2 = LRU.fromList Refuse 10 [(2 :: Int, 1, 2 :: Int), (1, 1, 1)]
      assertThrowsWithCaller "withTick negative" "withTick" $
        evaluate (Internal.withTick (-1) c2)
      assertThrowsWithCaller "withTick smaller than size" "withTick" $
        evaluate (Internal.withTick 1 c2)

tickRenumberingUnitTests :: TestTree
tickRenumberingUnitTests =
  testGroup
    "Tick counter renumbering"
    [ testCase "insert at maxBound renumbers cleanly and preserves order" $ do
        let c0 = Internal.withTick maxBound (LRU.fromList Refuse 10 [(2 :: Int, 2, "b"), (1, 2, "a")])
            c1 = LRU.insert 3 2 "c" c0
        assertEqual "order preserved" [(3, 2, "c"), (2, 2, "b"), (1, 2, "a")] (LRU.toList c1)
        assertEqual "nextTick reset to size" 3 (Internal.nextTick c1)

    , testCase "lookup hit at maxBound renumbers and promotes hit key" $ do
        let c0 = Internal.withTick maxBound (LRU.fromList Refuse 10 [(3 :: Int, 2, "c"), (2, 2, "b"), (1, 2, "a")])
        case LRU.lookup 1 c0 of
          Nothing -> assertFailure "expected hit for key 1"
          Just (v, c1) -> do
            assertEqual "value" "a" v
            assertEqual "key 1 promoted to MRU" [(1, 2, "a"), (3, 2, "c"), (2, 2, "b")] (LRU.toList c1)
            assertBool "nextTick reset well below maxBound" (Internal.nextTick c1 == 4)

    , testCase "lookup miss at maxBound returns Nothing" $ do
        let c0 = Internal.withTick maxBound (LRU.fromList Refuse 10 [(1 :: Int, 2, "a")])
        assertEqual "miss" Nothing (LRU.lookup 99 c0)
    ]

readmeExamplesUnitTests :: TestTree
readmeExamplesUnitTests =
  testGroup
    "README examples"
    [ testCase "compiled README examples execute cleanly" runReadmeExamples
    , testCase "all fenced haskell blocks in README.md appear verbatim in test/ReadmeExamples.hs" $ do
        readme <- readFile "README.md"
        compiled <- readFile "test/ReadmeExamples.hs"
        let blocks = extractHaskellBlocks (lines readme)
        assertBool "expected at least 2 haskell blocks in README.md" (length blocks >= 2)
        mapM_
          (\blk -> assertBool ("README block missing from test/ReadmeExamples.hs:\n" ++ blk) (blk `isInfixOf` compiled))
          blocks
    ]
  where
    extractHaskellBlocks :: [String] -> [String]
    extractHaskellBlocks [] = []
    extractHaskellBlocks (l : ls)
      | l == "```haskell" =
          let (body, rest) = break (== "```") ls
          in unlines body : extractHaskellBlocks (drop 1 rest)
      | otherwise = extractHaskellBlocks ls

assertThrowsErrorCall :: String -> IO a -> Assertion
assertThrowsErrorCall msg action = do
  res <- try action
  case res of
    Left (ErrorCall _) -> pure ()
    Right _            -> assertFailure (msg ++ ": expected ErrorCall, but succeeded")

assertThrowsWithCaller :: String -> String -> IO a -> Assertion
assertThrowsWithCaller desc expectedNeedle action = do
  res <- try action
  case res of
#if MIN_VERSION_base(4,20,0)
    Left (se :: SomeException) -> do
      let rendered = displayException se
          context = displayExceptionContext (someExceptionContext se)
      assertBool
        ("expected ErrorCall from " ++ desc ++ ", got:\n" ++ rendered)
        (isJust (fromException se :: Maybe ErrorCall))
      assertBool
        ("expected '" ++ expectedNeedle ++ "' in error for " ++ desc ++ ":\n" ++ rendered)
        (expectedNeedle `isInfixOf` rendered)
      assertBool
        ("expected caller location 'test/Main.hs' in exception context for " ++ desc ++ ":\n" ++ context)
        ("test/Main.hs" `isInfixOf` context)
#else
    Left (ErrorCallWithLocation msg loc) -> do
      assertBool
        ("expected '" ++ expectedNeedle ++ "' in error for " ++ desc ++ ":\n" ++ msg)
        (expectedNeedle `isInfixOf` msg)
      assertBool
        ("expected caller location 'test/Main.hs' in call stack for " ++ desc ++ ":\n" ++ loc)
        ("test/Main.hs" `isInfixOf` loc)
#endif
    Right _ ->
      assertFailure ("expected ErrorCall from " ++ desc ++ ", but succeeded")

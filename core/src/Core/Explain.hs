{-# LANGUAGE OverloadedStrings #-}
-- | What compile time went to, binding by binding (--explain, and the
-- language server's hints): from what the reducer noted (Core.Reduce's
-- ExplainEvent).
module Core.Explain (BindingCost(..), explainSummary, costHint) where

import qualified Data.Map.Strict as Map
import Data.List (nub, sortOn, intercalate)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)
import Core.Reduce (ExplainEvent(..), sourceNameOf)

-- | A binding's compile time: its name (as written), its own reduction
-- (CPU seconds), what the interpreter allocated running its calls, and
-- what was done, a line each
data BindingCost = BindingCost
  { bcName :: Text
  , bcSecs :: Double
  , bcAlloc :: Int64
  , bcLines :: [String]
  }

-- | The bindings that took time or had work done, slowest first
explainSummary :: [(Text, ExplainEvent)] -> [BindingCost]
explainSummary evs =
  -- (one loaded from the module cache where its time, then, puts it)
  map fst $ sortOn (\(c, k) -> negate (bcSecs c + k))
    [ (BindingCost o (Map.findWithDefault 0 o times) (alloc es) (describe es), sum (cachedTimes es))
    | (o, es) <- Map.toList byOwner, not (T.null o) ]
  where
    byOwner = Map.fromListWith (flip (++)) [ (o, [e]) | (o, e) <- evs ]
    times = Map.fromListWith (+) [ (o, t) | (o, ExplainTime t) <- evs ]
    cachedTimes es = [ t | ExplainCachedTime t <- es ]
    alloc es = sum ([ u | ExplainEval _ u _ <- es ] ++ [ u | ExplainComptime u _ <- es ])
    name = T.unpack . sourceNameOf
    describe es =
      let runs = [ (k, u, ok) | ExplainEval k u ok <- es ]
          cts = [ (u, ok) | ExplainComptime u ok <- es ]
          unr = Map.fromListWith max [ (name k, dpt) | ExplainUnroll k dpt <- es ]
          stops = Map.fromList [ (name k, why) | ExplainStopped k why <- es ]
      in filter (not . null)
           [ if null (cachedTimes es) then "" else
               "from the module cache (reducing it took " ++ showFFloat (Just 2) (sum (cachedTimes es)) " s when it was cached)"
           , if null runs then "" else
               "ran at compile time: " ++ show (length [ () | (_, _, True) <- runs ]) ++ " of "
               ++ show (length runs) ++ " calls (" ++ gibs (sum [ u | (_, u, _) <- runs ]) ++ " GiB allocated; "
               ++ intercalate ", " (take 4 (nub [ name k | (k, _, _) <- runs ])) ++ ")"
           , if null cts then "" else
               "comptime: " ++ show (length cts) ++ " (" ++ gibs (sum (map fst cts)) ++ " GiB allocated)"
           , if Map.null unr then "" else
               "unrolled: " ++ intercalate ", " [ k ++ " to depth " ++ show dpt | (k, dpt) <- take 5 (sortOn (negate . snd) (Map.toList unr)) ]
           , if Map.null stops then "" else
               "left for the program: " ++ intercalate "; " [ k ++ " (unrolling stopped: " ++ T.unpack why ++ ")" | (k, why) <- take 4 (Map.toList stops) ]
           ]

gibs :: Int64 -> String
gibs x = showFFloat (Just 2) (fromIntegral x / (1024 * 1024 * 1024) :: Double) ""

-- | A one-line hint for an editor, when the binding's compile time is worth
-- one (a tenth of a second, a tenth of a GiB, or unrolling stopped)
costHint :: BindingCost -> Maybe Text
costHint bc
  | bcSecs bc >= 0.1 || bcAlloc bc >= 100 * 1024 * 1024 || any ("left for" `isPrefix`) (bcLines bc) =
      Just (T.pack ("compile: " ++ showFFloat (Just 2) (bcSecs bc) " s"
                    ++ (if bcAlloc bc > 0 then ", " ++ gibs (bcAlloc bc) ++ " GiB run" else "")
                    ++ (if any ("left for" `isPrefix`) (bcLines bc) then ", some left for run time" else "")))
  | otherwise = Nothing
  where isPrefix p s = take (length p) s == p

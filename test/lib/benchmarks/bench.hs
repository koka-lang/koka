-- Data.Set (weight-balanced trees, split/link set operations).
import qualified Data.Set as S
import Data.List (foldl')
import GHC.Clock (getMonotonicTimeNSec)
import Control.Exception (evaluate)
import System.Environment (getArgs)
import Text.Printf
import Control.Monad (when)
hash :: Int -> Int
hash i = (i * 7919) `mod` 10000019

-- Depends on the repetition, so GHC cannot share one result across repetitions.
{-# NOINLINE pick #-}
pick :: Int -> a -> a
pick _ x = x

bench :: Ord k => String -> Bool -> (Int -> k) -> (k -> Int) -> IO ()
bench kt consume mk num = do
  cases <- filter (not . null) . lines <$> readFile "cases.txt"
  let build lo n = foldl' (flip S.insert) S.empty (map mk [lo .. lo + n - 1])
      run op t1 t2 n1 = case op of
        "remove" -> S.size (foldl' (\s i -> S.delete (mk (i * 3 `mod` n1 + 1)) s) t1 [1 .. n1])
        "fold" -> S.foldl' (\s x -> s + num x) 0 t1 `mod` 2
        "build" -> S.size (build 1 n1)
        "lookup" -> length (filter (\i -> S.member (mk (i * 3)) t1) [1 .. n1])
        "union" -> S.size (S.union t1 t2)
        "inter" -> S.size (S.intersection t1 t2)
        "diff" -> S.size (S.difference t1 t2)
        _ -> if S.isSubsetOf t1 t2 then 1 else 0
      -- Fresh inputs for every repetition; the sets are persistent, so they only become garbage inside the timed loop.
      runConsume op n1 n2 s2 reps = when (op `elem` ["union", "inter", "diff"]) $ do
        ins <- mapM (\_ -> do x <- evaluate (build 1 n1); y <- evaluate (build s2 n2); return (x, y)) [1 .. reps]
        t0 <- getMonotonicTimeNSec
        let loop [] acc = return acc
            loop ((x, y) : rest) acc = do
              r <- evaluate (S.size (case op of "union" -> S.union x y; "inter" -> S.intersection x y; _ -> S.difference x y))
              loop rest (acc + r)
        acc <- loop ins (0 :: Int)
        t3 <- getMonotonicTimeNSec
        printf "haskell %s c-%s %d %d %.0f (%d)\n" kt op n1 n2 (fromIntegral (t3 - t0) / fromIntegral reps :: Double) acc
  mapM_ (\line -> do
    let [op, a, b, c] = words line
        (n1, n2, s2) = (read a, read b, read c) :: (Int, Int, Int)
        reps = max 3 (2000000 `div` (n1 + n2))
    if consume then runConsume op n1 n2 s2 reps else do
      t1 <- evaluate (build 1 n1)
      t2 <- evaluate (build s2 n2)
      t0 <- getMonotonicTimeNSec
      let loop r acc | r >= reps = return acc
                     | otherwise = do x <- evaluate (run op (pick r t1) (pick r t2) (pick r n1)); loop (r + 1) (acc + x)
      acc <- loop 0 (0 :: Int)
      t3 <- getMonotonicTimeNSec
      printf "haskell %s %s %d %d %.0f (%d)\n" kt op n1 n2 (fromIntegral (t3 - t0) / fromIntegral reps :: Double) acc) cases

main :: IO ()
main = do
  args <- getArgs
  let kt = head args
      consume = drop 1 args == ["consume"]
  case kt of
    "int" -> bench "int" consume hash id
    "str" -> bench "str" consume (\i -> "key" ++ show (hash i)) length
    _ -> bench "pair" consume (\i -> let h = hash i in (h `mod` 1000, h `div` 1000)) fst

module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Snuggle (AgentId (..), Millis (..), classify)
import Snuggle.Sim
import Snuggle.Time (Late (..))
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  seedArg <- case args of
    [] -> pure 8842
    [s] | Just n <- readMaybe s -> pure n
    _ -> die "usage: snuggle [SEED]"
  let report = simulate (defaultConfig seedArg)
      count p = length (filter (p . snd) (happenings report))
  mapM_ (TIO.putStrLn . narrate) (happenings report)
  putStrLn ""
  putStrLn ("seed " ++ show seedArg)
  putStrLn ("  hugs agreed:            " ++ show (count (\case Embraced {} -> True; _ -> False)))
  putStrLn ("  respectful distances:   " ++ show (count (\case Distanced {} -> True; _ -> False)))
  putStrLn ("  frames lost:            " ++ show (count (\case Lost {} -> True; _ -> False)))
  putStrLn ("  forgeries refused:      " ++ show (count (\case Forged {} -> True; _ -> False)))
  putStrLn ("  egress warnings:        " ++ show (count (\case Warned {} -> True; _ -> False)))
  putStrLn ("  final topology:         " ++ show (classify (finalPile report)))
  case late report of
    [] -> putStrLn "  Section 6 violations:   none"
    violations -> do
      putStrLn "  Section 6 violations:"
      mapM_ (putStrLn . ("    " ++) . describe) violations
  where
    describe (Late (AgentId a) (Millis t0) (Millis t1)) =
      T.unpack a ++ " warned at " ++ show t0 ++ " ms and was not free until " ++ show t1 ++ " ms"

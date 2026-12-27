{- | Measures how long GHC takes to build an application which uses beam.

The application is the @Chinook@ modules next to this file. They are never run:
each benchmark is one run of GHC, which compiles either a single module or the
whole application.
-}
module Main (main) where

import Control.Monad (when)
import Data.Maybe (isNothing)
import Data.Version (showVersion)
import System.Directory (findExecutable)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (die, exitWith)
import System.FilePath ((<.>), (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info (fullCompilerVersion)
import System.Process (callProcess, rawSystem, readProcess)
import Test.Tasty (localOption, withResource)
import Test.Tasty.Bench (Benchmark, TimeMode (WallTime), bench, bgroup, defaultMain, whnfIO)

main :: IO ()
main = do
  -- GHC has to be told where cabal put beam and its dependencies.
  -- 'cabal exec' does that, by setting GHC_ENVIRONMENT.
  environment <- lookupEnv "GHC_ENVIRONMENT"
  if isNothing environment
    then do
      self <- getExecutablePath
      args <- getArgs
      rawSystem "cabal" (["-v0", "exec", "--", self] <> args) >>= exitWith
    else do
      ghc <- findGhc
      withSystemTempDirectory "beam-build-time" $ \dir ->
        -- The time is spent in GHC, not in this process, so
        -- the default of measuring CPU time would see none of it.
        defaultMain [localOption WallTime (buildTime ghc dir level) | level <- ["-O0", "-O1"]]

buildTime :: FilePath -> FilePath -> String -> Benchmark
buildTime ghc dir level =
  -- Compiling a single module needs the interface files of
  -- the modules it imports, so everything is built once first.
  withResource buildAll pure $ \built ->
    bgroup level $
      bench "whole application" (whnfIO (built >> buildAll))
        : [bench name (whnfIO (built >> compile ["-c"] [name])) | name <- modules]
 where
  buildAll = compile ["--make"] modules
  compile mode names =
    callProcess ghc $
      mode
        <> [level, "-v0", "-w", "-fforce-recomp", "-i" <> sourceDir, "-outputdir", dir </> level]
        <> map modulePath names

-- | In dependency order.
modules :: [String]
modules = ["Schema", "Queries", "Statements", "Migration"]

modulePath :: String -> FilePath
modulePath name = sourceDir </> "Chinook" </> name <.> "hs"

-- | Relative to the root of the package, where cabal runs benchmarks.
sourceDir :: FilePath
sourceDir = "bench" </> "build-time"

{- | The GHC to measure, which can only be the one that beam was built with:
no other version can read beam's interface files.
-}
findGhc :: IO FilePath
findGhc = do
  found <- findExecutable "ghc"
  case found of
    Nothing -> die "No ghc on the PATH"
    Just ghc -> do
      version <- readProcess ghc ["--numeric-version"] ""
      when (lines version /= [expected]) $
        die ("The ghc on the PATH should be version " <> expected <> ", but is " <> version)
      pure ghc
 where
  expected = showVersion fullCompilerVersion

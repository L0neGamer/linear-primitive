{-# LANGUAGE LinearTypes #-}

module Main (main) where

import System.IO.Linear qualified as IO
import Control.Functor.Linear qualified as Control
import Unsafe.Linear qualified as Unsafe
import Data.Unrestricted.Linear qualified as Linear
import Control.Monad.Primitive.Linear

main :: IO ()
main = do
  -- segfaults in ghci!
  print "keep alive test"
  IO.withLinearIO $ Control.fmap Linear.move
    (keepAliveWith "hi there" (\s -> IO.fromSystemIO (Unsafe.toLinear print s)))


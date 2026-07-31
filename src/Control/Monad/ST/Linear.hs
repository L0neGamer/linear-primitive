{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE QualifiedDo #-}

module Control.Monad.ST.Linear where

import GHC.Prim (State#, RealWorld)
import GHC.Magic (runRW#)
import Control.Functor.Linear qualified as Control
import Data.Functor.Linear qualified as Data
import Unsafe.Linear qualified as Unsafe
-- import Control.Monad.Fix.Linear
-- import Control.Exception
import System.IO.Linear qualified as IO
import Control.Exception (BlockedIndefinitelyOnMVar(BlockedIndefinitelyOnMVar), NonTermination (NonTermination), throwIO, catch)
import Control.Monad.Fix.Linear (MonadFix (..))
import Control.Concurrent.MVar qualified as MVar
import GHC.IO.Unsafe qualified as Unsafe.IO
import qualified Data.Functor
-- import Control.Monad qualified as Monad
import GHC.Types qualified
import System.IO (fixIO)

newtype ST s a = ST (STRep s a)
  deriving (Data.Functor, Data.Applicative) via (Control.Data (ST s))

type STRep s a = State# s %1 -> (# State# s , a #)

instance Control.Functor (ST s) where
  fmap f (ST fs) = ST $ \s -> case fs s of
    (# s', a #) -> (# s', f a #)

instance Control.Applicative (ST s) where
  pure a = ST (\s -> (# s, a #))

  (<*>) = Control.ap

instance Control.Monad (ST s) where
  (ST m) >>= k
    = ST (\ s ->
      case m s of { (# new_s, r #) ->
    case k r of { ST k2 -> k2 new_s }})

runST :: (forall s. ST s a) %1 -> a
runST (ST stRep) = Unsafe.toLinear runRWLinear stRep
  where
  -- it's ok to toss the state here because it is not something we need to consume
  runRWLinear :: (State# RealWorld %1 -> (# State# RealWorld, a #)) -> a
  runRWLinear f = case runRW# (Unsafe.toLinear f) of
    (# _, a #) -> a

unsafeIOToST :: IO.IO a %1 -> ST s a
unsafeIOToST (IO.IO io) = ST $ \s -> Unsafe.coerce io s

unsafeSTToIO :: ST s a %1 -> IO.IO a
unsafeSTToIO (ST m) = IO.IO (Unsafe.coerce m)

fixST :: forall a s. Dupable a => (a %1 -> ST s a) %1 -> ST s a
fixST = Unsafe.toLinear doFixIOWith
  where
  doFixIOWith :: (a %1 -> ST s a) %1 -> ST s a
  doFixIOWith f = unsafeIOToST Control.do
    Ur m <- IO.fromSystemIO (Data.Functor.fmap Ur MVar.newEmptyMVar)
    ans <- IO.fromSystemIO (Unsafe.IO.unsafeDupableInterleaveIO $
      MVar.readMVar m `Control.Exception.catch` \BlockedIndefinitelyOnMVar ->
        Control.Exception.throwIO NonTermination
      )
    let !(IO.IO resultAction) = unsafeSTToIO (f ans)
    result <- IO.IO $ \s -> resultAction s
    let !(result', result'') = dup result
    IO.fromSystemIO $ Unsafe.toLinear2 MVar.putMVar m result'
    Control.return result''

-- instance MonadFix (ST s) where
--   mfix = fixST
  -- mfix f = unsafeIOToST
  --   (IO.fromSystemIO
  --     (Unsafe.toLinear fixIO
  --       (\a -> IO.withLinearIO (unsafeSTToIO (f a))
  --       )
  --     )
  --   )
  --   where
  --   runFixIO :: (a %1 -> GHC.Types.IO a) %1 -> GHC.Types.IO a
  --   runFixIO g = 
  --     (Unsafe.toLinear fixIO
  --       (\a -> IO.withLinearIO (unsafeSTToIO (g a))
  --       )
  --     )

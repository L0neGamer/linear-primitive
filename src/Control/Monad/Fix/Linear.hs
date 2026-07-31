
module Control.Monad.Fix.Linear where

import Control.Functor.Linear qualified as Control
import Data.Functor.Identity (Identity (..))
import qualified System.IO.Linear as IO
import Control.Exception (BlockedIndefinitelyOnMVar(..), NonTermination (..))
import qualified Data.Functor
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception
import qualified GHC.IO as Unsafe.IO
import qualified Unsafe.Linear as Unsafe

class (Control.Monad m) => MonadFix m where
  mfix :: (a %1 -> m a) %1 -> m a

instance MonadFix Identity where
  mfix f = Identity (fix (unIdentity . f))
    where
    unIdentity :: Identity a %1 -> a
    unIdentity (Identity a) = a

fix :: (a %1 -> a) %1 -> a
fix f = let x = f x in x

fixIO :: Dupable a => (a %1 -> IO.IO a) %1 -> IO.IO a
fixIO f = Control.do
  Ur m <- IO.fromSystemIO (Data.Functor.fmap Ur MVar.newEmptyMVar)
  ans <- IO.fromSystemIO (Unsafe.IO.unsafeDupableInterleaveIO $
    MVar.readMVar m `Control.Exception.catch` \BlockedIndefinitelyOnMVar ->
      Control.Exception.throwIO NonTermination
    )
  let !(IO.IO resultAction) = f ans
  result <- IO.IO $ \s -> resultAction s
  let !(result', result'') = dup result
  IO.fromSystemIO $ Unsafe.toLinear (MVar.putMVar m) result'
  Control.return result''

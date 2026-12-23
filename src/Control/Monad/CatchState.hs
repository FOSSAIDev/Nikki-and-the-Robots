{-# language FlexibleInstances, MultiParamTypeClasses, DeriveFunctor, RankNTypes #-}

-- | state monad that can be caught

module Control.Monad.CatchState (
    CatchState,
    runCatchState,
  ) where


import Control.Monad.State.Class
import Control.Monad.IO.Class
import Control.Monad.Catch as Catch

import Control.Concurrent.MVar

import Utils


-- | Uses an MVar internally to access the state.
-- Makes sure, the MVar is not empty for a longer time
-- (nor when an exception can be thrown.)
data CatchState state m a =
    CatchState {innerAction :: (MVar state -> m a)}
  deriving (Functor)

instance Applicative m => Applicative (CatchState state m) where
  pure a = CatchState $ const $ pure a
  CatchState f <*> CatchState a = CatchState $ \ mvar ->
    f mvar <*> a mvar

instance Monad m => Monad (CatchState state m) where
    (CatchState a) >>= b =
        CatchState $ \ mvar -> do
            tmp <- a mvar
            innerAction (b tmp) mvar
    return x = CatchState (const $ return x)
instance (MonadIO m, MonadMask m) => MonadState state (CatchState state m) where
    get = CatchState $ \ mvar ->
        mask_ $ io $ readMVar mvar
    put state = CatchState $ \ mvar ->
        mask_ $ io $ ignore $ swapMVar mvar state
instance MonadIO m => MonadIO (CatchState state m) where
    liftIO = CatchState . const . liftIO
instance MonadThrow m => MonadThrow (CatchState state m) where
    throwM = CatchState . const . throwM
instance MonadCatch m => MonadCatch (CatchState state m) where
    catch (CatchState action) handler = CatchState $ \ mvar ->
        Catch.catch (action mvar) (\ e -> innerAction (handler e) mvar)
instance MonadMask m => MonadMask (CatchState state m) where
    mask f = CatchState $ \ mvar ->
        Catch.mask $ \ unmasked ->
            innerAction (f (liftUnmasked unmasked)) mvar
    uninterruptibleMask f = CatchState $ \ mvar ->
        Catch.uninterruptibleMask $ \ unmasked ->
            innerAction (f (liftUnmasked unmasked)) mvar
    generalBracket acquire release use = CatchState $ \ mvar ->
        Catch.generalBracket
            (innerAction acquire mvar)
            (\ resource exitCase -> innerAction (release resource exitCase) mvar)
            (\ resource -> innerAction (use resource) mvar)

-- | Lifts the restore function supplied by 'mask' to 'CatchState'.
liftUnmasked :: (forall a. m a -> m a)
             -> (forall a. CatchState state m a -> CatchState state m a)
liftUnmasked unmasked action = CatchState $ \ mvar ->
    unmasked $ innerAction action mvar

runCatchState :: MonadIO m => CatchState state m a -> state -> m (a, state)
runCatchState (CatchState action) state = do
    mvar <- io $ newMVar state
    a <- action mvar
    endState <- io $ takeMVar mvar
    return (a, endState)

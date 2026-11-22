module Run.Monad (
    TestRun(..),
    GlobalTestEnv(..),
    SingleTestEnv(..),
    TestState(..),
    TestOptions(..), defaultTestOptions,
    ConfigTool(..),
    Failed(..),

    finally,
    forkTest,
    forkTestUsing,

    getCurrentTimeout,
) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as CE
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.Writer

import Data.Map (Map)
import Data.Scientific
import Data.Set (Set)
import Data.Text qualified as T

import Config
import {-# SOURCE #-} GDB
import Network.Ip
import Output
import {-# SOURCE #-} Process
import Script.Expr
import Script.Object

newtype TestRun a = TestRun { fromTestRun :: ReaderT ( SingleTestEnv, TestState ) (ExceptT Failed (WriterT [ SomeObject TestRun ] IO)) a }
  deriving
    ( Functor, Applicative, Monad
    , MonadReader ( SingleTestEnv, TestState )
    , MonadWriter [ SomeObject TestRun ]
    )

data GlobalTestEnv = GlobalTestEnv
    { teOutput :: Output
    , teOptions :: TestOptions
    , teDefaultTool :: FilePath
    , teProcTools :: [ ( ProcName, FilePath ) ]
    }

data SingleTestEnv = SingleTestEnv
    { teGlobal :: GlobalTestEnv
    , teFailed :: TVar (Maybe Failed)
    , teTestDir :: FilePath
    , teNextObjId :: MVar Int
    , teNextProcId :: MVar Int
    , teProcesses :: MVar [ Process ]
    , teTimeout :: MVar ( Scientific, Integer ) -- ( positive timeout, number of zero multiplications )
    , teGDB :: Maybe (MVar GDB)
    }

data TestState = TestState
    { tsGlobals :: GlobalDefs
    , tsLocals :: [ ( VarName, SomeExpr ) ]
    , tsDisconnectedUp :: Set NetworkNamespace
    , tsDisconnectedBridge :: Set NetworkNamespace
    , tsNodePacketLoss :: Map NetworkNamespace Scientific
    }

data TestOptions = TestOptions
    { optDefaultTool :: Maybe ConfigTool
    , optProcTools :: [ ( ProcName, ConfigTool ) ]
    , optTestDir :: FilePath
    , optTimeout :: Maybe Scientific
    , optTcpdump :: Maybe FilePath
    , optGDB :: Bool
    , optForce :: Bool
    , optKeep :: Bool
    , optRepeat :: Int
    , optKeepGoing :: Bool
    , optWait :: Bool
    , optHookTestResult :: TestName -> Bool -> IO ()
    }

defaultTestOptions :: TestOptions
defaultTestOptions = TestOptions
    { optDefaultTool = Nothing
    , optProcTools = []
    , optTestDir = ".test"
    , optTimeout = Nothing
    , optTcpdump = Nothing
    , optGDB = False
    , optForce = False
    , optKeep = False
    , optRepeat = 1
    , optKeepGoing = False
    , optWait = False
    , optHookTestResult = \_ _ -> return ()
    }

data Failed = Failed
            | ProcessCrashed Process

instance MonadFail TestRun where
    fail str = do
        outLine OutputError Nothing $ T.pack str
        throwError Failed

instance MonadError Failed TestRun where
    throwError failed = do
        failedVar <- asks $ teFailed . fst
        liftIO $ atomically $ modifyTVar failedVar (`mplus` Just failed)

        te <- asks fst
        case failed of
            ProcessCrashed _ | Just mgdb <- teGDB te -> do
                maybe (return ()) gdbSession =<< liftIO (tryTakeMVar mgdb)
            _ -> return ()

        TestRun $ throwError failed

    catchError (TestRun act) handler = TestRun $ catchError act $ fromTestRun . handler

instance MonadIO TestRun where
    liftIO act = do
        TestRun (liftIO (CE.try @CE.SomeException act)) >>= \case
            Right x -> return x
            Left err
                | Just async <- CE.fromException @CE.SomeAsyncException err
                -> TestRun (liftIO (CE.throwIO async))
                | otherwise
                -> do
                    -- avoid call to this liftIO and potential throw-catch cycle from the write
                    out <- getOutput
                    TestRun (liftIO (flip runReaderT out $ outLine OutputError Nothing $ T.pack $ show err))
                    throwError Failed

instance MonadEval TestRun where
    askGlobalDefs = asks (tsGlobals . snd)
    askDictionary = asks (tsLocals . snd)
    withDictionary f = local (fmap $ \s -> s { tsLocals = f (tsLocals s) })

instance MonadOutput TestRun where
    getOutput = asks $ teOutput . teGlobal . fst


finally :: MonadError e m => m a -> m b -> m a
finally act handler = do
    x <- act `catchError` \e -> handler >> throwError e
    void handler
    return x

forkTest :: TestRun () -> TestRun ThreadId
forkTest = forkTestUsing forkIO

forkTestUsing :: (IO () -> IO ThreadId) -> TestRun () -> TestRun ThreadId
forkTestUsing fork act = do
    tenv <- ask
    liftIO $ fork $ do
        ( res, [] ) <- runWriterT (runExceptT $ flip runReaderT tenv $ fromTestRun act)
        case res of
            Left e -> atomically $ writeTVar (teFailed $ fst tenv) (Just e)
            Right () -> return ()

getCurrentTimeout :: TestRun Scientific
getCurrentTimeout = do
    ( timeout, zeros ) <- liftIO . readMVar =<< asks (teTimeout . fst)
    return $ if zeros > 0 then 0
                          else timeout

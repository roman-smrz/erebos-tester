module Test (
    Test(..),
    Tag(..),
    TestStep(..),
    TestBlock(..),

    MultiplyTimeout(..),
) where

import Control.Concurrent.MVar
import Control.Monad.Except
import Control.Monad.Reader

import Data.Bifunctor
import Data.Scientific
import Data.Text (Text, pack)
import Data.Typeable

import Network
import Output
import Process
import Run.Monad
import Script.Expr
import Script.Expr.Class
import Script.Object
import Script.Shell

data Test = Test
    { testName :: TestName
    , testTags :: [ Expr Tag ]
    , testSteps :: Expr (TestStep ())
    }

instance ExprType Test where
    textExprTypeParen _ _ = "Test"
    textExprValueParen _ _ = "<test>"

data Tag = Tag ModuleName VarName
    deriving (Eq)

instance ExprType Tag where
    textExprTypeParen _ _ = "Tag"
    textExprValueParen _ (Tag mname vname) = "<tag:" <> textModuleName mname <> "." <> textVarName vname <> ">"

data TestBlock a where
    EmptyTestBlock :: TestBlock ()
    TestBlockStep :: TestBlock b -> TestStep a -> TestBlock a
    IgnoreTestBlockResult :: TestBlock a -> TestBlock ()

bappend :: TestBlock b -> TestBlock a -> TestBlock a
bappend EmptyTestBlock block = block
bappend block EmptyTestBlock = IgnoreTestBlockResult block
bappend block (TestBlockStep block' step) = TestBlockStep (block `bappend` block') step
bappend block (IgnoreTestBlockResult block') = IgnoreTestBlockResult (block `bappend` block')

instance Semigroup (TestBlock ()) where
    (<>) = bappend

instance Monoid (TestBlock ()) where
    mempty = EmptyTestBlock

data TestStep a where
    Scope :: TestBlock a -> TestStep a
    CreateObject :: forall o. ObjectType TestRun o => Proxy o -> ConstructorArgs o -> TestStep (Object TestRun o)
    Subnet :: TypedVarName Network -> Network -> (Network -> TestStep a) -> TestStep a
    DeclNode :: TypedVarName Node -> Network -> (Node -> TestStep a) -> TestStep a
    Spawn :: TypedVarName Process -> Either Network Node -> [ Text ] -> Maybe Signal -> (Process -> TestStep a) -> TestStep a
    SpawnShell :: Maybe (TypedVarName Process) -> Node -> ShellScript -> (Process -> TestStep a) -> TestStep a
    Send :: Process -> Text -> TestStep ()
    Expect :: CallStack -> SourceLine -> Process -> Traced Regex -> Scientific -> [ TypedVarName Text ] -> ([ Text ] -> TestStep a) -> TestStep a
    Flush :: Process -> Maybe Regex -> TestStep ()
    Guard :: CallStack -> Bool -> TestStep ()
    DisconnectNode :: Node -> TestStep a -> TestStep a
    DisconnectNodes :: Network -> TestStep a -> TestStep a
    DisconnectUpstream :: Network -> TestStep a -> TestStep a
    PacketLoss :: Scientific -> Node -> TestStep a -> TestStep a
    Wait :: TestStep ()

instance ExprType a => ExprType (TestBlock a) where
    textExprTypeParen p _ = textExprTypeConstr1 @TestBlock p Proxy (\p' -> textExprTypeParen @a p' Proxy)
    textExprValueParen _ _ = "<test-block>"
    matchTypeConstructor _ = TypeDeconstructor1 Proxy Proxy

instance ExprTypeConstr1 TestBlock where
    textExprTypeConstr1 p _ x = textParen p $ "TestBlock" <> textWordSep (x True)

instance ExprType a => ExprType (TestStep a) where
    textExprTypeParen _ _ = "TestStep"
    textExprValueParen _ _ = "<test-step>"


data MultiplyTimeout = MultiplyTimeout Scientific

instance ObjectType TestRun MultiplyTimeout where
    type ConstructorArgs MultiplyTimeout = Scientific

    textObjectType _ _ _ = "MultiplyTimeout"
    textObjectValue _ _ (MultiplyTimeout x) = pack (show x) <> "@MultiplyTimeout"

    createObject oid timeout
        | timeout >= 0 = do
            var <- asks (teTimeout . fst)
            liftIO $ modifyMVar_ var $ return .
                (if timeout == 0 then second (+ 1) else first (* timeout))
            return $ Object oid $ MultiplyTimeout timeout

        | otherwise = do
            outLine OutputError Nothing "timeout must not be negative"
            throwError Failed

    destroyObject Object { objImpl = MultiplyTimeout timeout } = do
        var <- asks (teTimeout . fst)
        liftIO $ modifyMVar_ var $ return .
            (if timeout == 0 then second (subtract 1) else first (/ timeout))

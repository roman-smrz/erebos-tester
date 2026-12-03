module Script.Expr.Class (
    ExprType(..),
    ExprTypeConstr1(..),
    textExprType, textExprValue,
    textParen, textWordSep,
    TypeDeconstructor(..),
    RecordSelector(..),
    ExprListUnpacker(..),
    ExprEnumerator(..),
) where

import Data.Kind
import Data.Maybe
import Data.Scientific
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable
import Data.Void

class Typeable a => ExprType a where
    textExprTypeParen :: Bool -> proxy a -> Text
    textExprValueParen :: Bool -> a -> Text

    matchTypeConstructor :: proxy a -> TypeDeconstructor a
    matchTypeConstructor _ = NoTypeDeconstructor

    recordMembers :: [(Text, RecordSelector a)]
    recordMembers = []

    exprExpansionConvTo :: ExprType b => Maybe (a -> b)
    exprExpansionConvTo = Nothing

    exprExpansionConvFrom :: ExprType b => Maybe (b -> a)
    exprExpansionConvFrom = Nothing

    exprListUnpacker :: proxy a -> Maybe (ExprListUnpacker a)
    exprListUnpacker _ = Nothing

    exprEnumerator :: proxy a -> Maybe (ExprEnumerator a)
    exprEnumerator _ = Nothing

class (Typeable a, forall b. ExprType b => ExprType (a b)) => ExprTypeConstr1 (a :: Type -> Type) where
    textExprTypeConstr1 :: Bool -> proxy a -> (Bool -> Text) -> Text

textExprType :: ExprType a => proxy a -> Text
textExprType = textExprTypeParen False

textExprValue :: ExprType a => a -> Text
textExprValue = textExprValueParen False

textParen :: Bool -> Text -> Text
textParen False x = x
textParen True x = "(" <> x <> ")"

textWordSep :: Text -> Text
textWordSep t | T.null t = t
              | otherwise = " " <> t

data TypeDeconstructor a
    = NoTypeDeconstructor
    | forall c x. (ExprTypeConstr1 c, ExprType x, c x ~ a) => TypeDeconstructor1 (Proxy c) (Proxy x)


data RecordSelector a = forall b. ExprType b => RecordSelector (a -> b)

data ExprListUnpacker a = forall e. ExprType e => ExprListUnpacker (a -> [e]) (Proxy a -> Proxy e)

data ExprEnumerator a = ExprEnumerator (a -> a -> [a]) (a -> a -> a -> [a])


instance ExprType () where
    textExprTypeParen _ _ = "Unit"
    textExprValueParen _ () = "()"

instance ExprType Integer where
    textExprTypeParen _ _ = "Integer"
    textExprValueParen p x = textParen (p && x < 0) $ T.pack (show x)

    exprExpansionConvTo = listToMaybe $ catMaybes
        [ cast (T.pack . show :: Integer -> Text)
        ]

    exprEnumerator _ = Just $ ExprEnumerator enumFromTo enumFromThenTo

instance ExprType Scientific where
    textExprTypeParen _ _ = "Number"
    textExprValueParen p x = textParen (p && x < 0) $ T.pack (show x)

    exprExpansionConvTo = listToMaybe $ catMaybes
        [ cast (T.pack . show :: Scientific -> Text)
        ]

instance ExprType Bool where
    textExprTypeParen _ _ = "Bool"
    textExprValueParen _ True = "True"
    textExprValueParen _ False = "False"

instance ExprType Text where
    textExprTypeParen _ _ = "String"
    textExprValueParen _ x = T.pack (show x)

instance ExprType Void where
    textExprTypeParen _ _ = "Void"
    textExprValueParen _ _ = "<void>"

instance ExprType a => ExprType [ a ] where
    textExprTypeParen p _ = textExprTypeConstr1 @[] p Proxy (\p' -> textExprTypeParen @a p' Proxy)
    textExprValueParen _ x = "[" <> T.intercalate ", " (map textExprValue x) <> "]"
    matchTypeConstructor _ = TypeDeconstructor1 Proxy Proxy

    exprListUnpacker _ = Just $ ExprListUnpacker id (const Proxy)

instance ExprTypeConstr1 [] where
    textExprTypeConstr1 _ _ x = "[" <> x False <> "]"

instance ExprType a => ExprType (Maybe a) where
    textExprTypeParen _ _ = textExprTypeParen @a True Proxy <> "?"
    textExprValueParen p (Just x) = textExprValueParen p x
    textExprValueParen _ Nothing = "Nothing"

instance (ExprType a, ExprType b) => ExprType (Either a b) where
    textExprTypeParen p _ = textParen p $ textExprTypeParen @a True Proxy <> "|" <> textExprTypeParen @b True Proxy
    textExprValueParen p (Left x) = textParen p $ "Left " <> textExprValueParen True x
    textExprValueParen p (Right x) = textParen p $ "Right " <> textExprValueParen True x

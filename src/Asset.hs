module Asset (
    Asset(..),
    AssetPath(..), textAssetPath,
) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable

import Script.Expr.Class

data Asset = Asset
    { assetPath :: AssetPath
    }

newtype AssetPath = AssetPath FilePath

textAssetPath :: AssetPath -> Text
textAssetPath (AssetPath path) = T.pack path

instance ExprType Asset where
    textExprTypeParen _ _ = "Asset"
    textExprValueParen _ asset = "asset:" <> textAssetPath (assetPath asset)

    recordMembers =
        [ ( "path", RecordSelector $ assetPath )
        ]

instance ExprType AssetPath where
    textExprTypeParen _ _ = "Filepath"
    textExprValueParen p = textParen p . ("filepath:" <>) . textAssetPath

    exprExpansionConvTo = cast textAssetPath

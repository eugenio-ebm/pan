module Pan.Val
  ( Val (..)
  , ppVal
  ) where

import Pan.Expr
  ( Expr
  )

data Val
  = Clo String Expr [(String, Val)]
  | Int Integer
  deriving (Eq, Show)

ppVal :: Val -> String
ppVal (Clo _ _ _) = "<closure>"
ppVal (Int v) = show v

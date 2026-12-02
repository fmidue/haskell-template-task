module Haskell.Template.Detection.Helper (
  unwrapParens,
) where

import Language.Haskell.Exts (Exp (..))

-- | Unwraps an expression from parentheses
unwrapParens :: Exp a -> Exp a
unwrapParens (Paren _ e) = unwrapParens e
unwrapParens e = e

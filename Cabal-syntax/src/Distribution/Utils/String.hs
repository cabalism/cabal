module Distribution.Utils.String
  ( trim
  ) where

import Data.List (dropWhileEnd)
import GHC.Unicode (isSpace)

-- @since 3.8.0.0
-- | Trimming only ever shortens.  LiquidHaskell ships this fact about
-- 'dropWhile' but not about 'dropWhileEnd', which is assumed here.
{-@ assume dropWhileEnd :: (a -> Bool) -> xs:[a] -> {v:[a] | len v <= len xs} @-}

{-@ trim :: s:String -> {t:String | len t <= len s} @-}
trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

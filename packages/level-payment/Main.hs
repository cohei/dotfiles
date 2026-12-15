{-# LANGUAGE ViewPatterns #-}
import Numeric (expm1, log1p)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [read -> r, read -> n] -> print $ paymentRatio r n
    _ -> putStr usage

usage :: String
usage =
  unlines
  [ "NAME"
  , "     level-payment - ratio of payment to principal"
  , ""
  , "SYNOPSIS"
  , "     level-payment interest number-of-payments"
  ]

-- | ratio of payment to principal
paymentRatio
  :: Double -- ^ interest
  -> Int    -- ^ number of payments
  -> Double
paymentRatio 0 n = 1 / fromIntegral n
-- 1 - (1 + r) ^^ (- n), without subtracting two numbers close to 1 when r is small
paymentRatio r n = r / negate (expm1 (negate (fromIntegral n) * log1p r))

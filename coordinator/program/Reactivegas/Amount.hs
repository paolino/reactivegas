{- |
Module      : Reactivegas.Amount
Description : Amounts as people write them
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The rules count cents; people write @12.50@.
-}
module Reactivegas.Amount
    ( readAmount
    , showAmount
    ) where

import Data.Char (isDigit)

{- | Read @12@, @12.5@ or @12.50@ (a comma works too) as cents. A sign, a
third decimal or anything else is an error, never a rounding.
-}
readAmount :: String -> Either String Integer
readAmount s = case break (`elem` (".," :: String)) s of
    (whole, "") | digits whole -> Right (read whole * 100)
    (whole, _ : cents)
        | digits whole
        , digits cents
        , length cents <= 2 ->
            Right (read whole * 100 + read (take 2 (cents <> "0")))
    _ -> Left ("not an amount: " <> show s <> " (write it like 12.50)")
  where
    digits x = not (null x) && all isDigit x

-- | Cents with two decimals.
showAmount :: Integer -> String
showAmount n = sign <> show whole <> "." <> pad (show cents)
  where
    sign = if n < 0 then "-" else ""
    (whole, cents) = abs n `divMod` 100
    pad x = replicate (2 - length x) '0' <> x

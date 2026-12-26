{- |
Module      : Reactivegas.Amount
Description : Amounts as people write them
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The rules count cents; people write @12.50@.
-}
module Reactivegas.Amount (
    readAmount,
    showAmount,
    showSum,
    readQuantity,
    showQuantity,
) where

import Data.Char (isDigit, isSpace, toLower)
import Data.List (dropWhileEnd, stripPrefix)
import Reactivegas.Supply (Measure (..))

{- | Read @12@, @12.5@ or @12.50@ (a comma works too) as cents, with a euro
sign before or after it if one likes. A minus sign, a third decimal, a euro
sign anywhere else or anything else is an error, never a rounding.
-}
readAmount :: String -> Either String Integer
readAmount s = case break (`elem` (".," :: String)) (unsigned (trimmed s)) of
    (whole, "") | digits whole -> Right (read whole * 100)
    (whole, _ : cents)
        | digits whole
        , digits cents
        , length cents <= 2 ->
            Right (read whole * 100 + read (take 2 (cents <> "0")))
    _ -> Left ("not an amount: \"" <> s <> "\" (write it like 12.50)")
  where
    trimmed = dropWhileEnd isSpace . dropWhile isSpace
    unsigned t = case stripPrefix "€" t of
        Just rest -> trimmed rest
        Nothing -> maybe t (trimmed . reverse) (stripPrefix "€" (reverse t))
    digits x = not (null x) && all isDigit x

-- | Cents with two decimals.
showAmount :: Integer -> String
showAmount n = sign <> show whole <> "." <> pad (show cents)
  where
    sign = if n < 0 then "-" else ""
    (whole, cents) = abs n `divMod` 100
    pad x = replicate (2 - length x) '0' <> x

{- | A sum as it is read, with the sign of the money. What is to be typed back
to a command is written with 'showAmount'.
-}
showSum :: Integer -> String
showSum n = showAmount n <> " €"

{- | Read a quantity as people write it: @6@ pieces, @500g@, @1.5kg@,
@250ml@ or @2l@. The rules count whole pieces, grams and millilitres, so a
fraction finer than that is an error.
-}
readQuantity :: String -> Either String (Integer, Measure)
readQuantity s = case map toLower unit of
    "" -> (,Piece) <$> whole 0
    "g" -> (,Gram) <$> whole 0
    "kg" -> (,Gram) <$> whole 3
    "ml" -> (,Millilitre) <$> whole 0
    "l" -> (,Millilitre) <$> whole 3
    _ -> wrong
  where
    (number, unit) = span (\c -> isDigit c || c `elem` (".," :: String)) s
    -- the number, counted in units a thousand times smaller when places is 3
    whole :: Int -> Either String Integer
    whole places = case break (`elem` (".," :: String)) number of
        (w, rest)
            | digits w
            , decimals <- drop 1 rest
            , null rest || digits decimals && length decimals <= places ->
                Right (read w * 10 ^ places + read ('0' : take places (decimals <> repeat '0')))
        _ -> wrong
    digits x = not (null x) && all isDigit x
    wrong = Left ("not a quantity: " <> show s <> " (write it like 500g, 1.5kg, 2l or 6)")

-- | A quantity as people write it, in the larger unit from a thousand up.
showQuantity :: Measure -> Integer -> String
showQuantity measure n = case measure of
    Piece -> show n
    Gram -> scaled "g" "kg"
    Millilitre -> scaled "ml" "l"
  where
    scaled small large
        | abs n < 1000 = show n <> small
        | otherwise = thousands <> large
    thousands =
        let (w, f) = abs n `divMod` 1000
            places = dropWhileEnd (== '0') (drop 1 (show (1000 + f)))
         in (if n < 0 then "-" else "") <> show w <> (if null places then "" else "." <> places)

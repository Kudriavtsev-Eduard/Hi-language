{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module HW5.Evaluator (eval) where

import Control.Monad.Except
import Control.Monad.Identity
import Data.Ratio
import Data.Text qualified as T
import HW5.Base

eval :: (Monad m) => HiExpr -> m (Either HiError HiValue)
eval = return . runIdentity . runExceptT . eval'

toValueNumber :: (Monad m) => HiValue -> ExceptT HiError m HiValue
toValueNumber num@(HiValueNumber _) = return num
-- toValueNumber (HiValueBool b) = return $ HiValueNumber (if b then 1 else 0)
toValueNumber _ = throwError HiErrorInvalidArgument

binaryNumEval :: (Monad m) => (Rational -> Rational -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
binaryNumEval func [HiValueNumber a, HiValueNumber b] = func a b
binaryNumEval f [a, b] = do
  aNum <- toValueNumber a
  bNum <- toValueNumber b
  binaryNumEval f [aNum, bNum]
binaryNumEval _ _ = throwError HiErrorArityMismatch

addEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
addEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, s2])
addEval args = binaryNumEval (\a b -> return $ HiValueNumber (a + b)) args

subEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
subEval = binaryNumEval (\a b -> return $ HiValueNumber (a - b))

numToInt :: (Monad m) => Rational -> ExceptT HiError m Int
numToInt num
  | denominator num == 1 = return $ fromIntegral (numerator num)
  | otherwise = throwError HiErrorInvalidArgument

mulEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
mulEval [HiValueString s, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueString (T.replicate n s)
mulEval args = binaryNumEval (\a b -> return $ HiValueNumber (a * b)) args

divEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
divEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, T.pack "/", s2])
divEval args = binaryNumEval (\a b -> if b == 0 then throwError HiErrorDivideByZero else return $ HiValueNumber (a / b)) args

toValueBool :: (Monad m) => HiValue -> ExceptT HiError m HiValue
toValueBool res@(HiValueBool _) = return res
toValueBool _ = throwError HiErrorInvalidArgument

binaryBoolEval :: (Monad m) => (Bool -> Bool -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
binaryBoolEval f [HiValueBool a, HiValueBool b] = return $ HiValueBool (f a b)
binaryBoolEval f [a, b] = do
  aBool <- toValueBool a
  bBool <- toValueBool b
  binaryBoolEval f [aBool, bBool]
binaryBoolEval _ _ = throwError HiErrorArityMismatch

andEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
andEval = binaryBoolEval (&&)

orEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
orEval = binaryBoolEval (||)

unaryEval :: (Monad m) => (HiValue -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
unaryEval func [a] = func a
unaryEval _ _ = throwError HiErrorArityMismatch

notEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
notEval =
  unaryEval
    ( \case
        HiValueBool a -> return $ HiValueBool (not a)
        _ -> throwError HiErrorInvalidArgument
    )

comparisonEval :: (Monad m) => (HiValue -> HiValue -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
comparisonEval comparator [a, b] = return $ HiValueBool (comparator a b)
comparisonEval _ _ = throwError HiErrorArityMismatch

ifEval :: (Monad m) => [HiExpr] -> ExceptT HiError m HiValue
ifEval [cond, first, second] = do
  evaluated <- eval' cond
  case evaluated of
    HiValueBool c -> if c then eval' first else eval' second
    _ -> throwError HiErrorInvalidArgument
ifEval _ = throwError HiErrorArityMismatch

stringOpEval :: (Monad m) => (T.Text -> HiValue) -> [HiValue] -> ExceptT HiError m HiValue
stringOpEval f [HiValueString str] = return $ f str
stringOpEval _ [_] = throwError HiErrorInvalidArgument
stringOpEval _ _ = throwError HiErrorArityMismatch

stringToStringEval :: (Monad m) => (T.Text -> T.Text) -> [HiValue] -> ExceptT HiError m HiValue
stringToStringEval f = stringOpEval (HiValueString . f)

lengthEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
lengthEval = stringOpEval (HiValueNumber . toRational . T.length)

toSliceIndex :: Int -> Int -> Int
toSliceIndex num len
  | num >= 0 = num
  | num + len < 0 = len + 1
  | otherwise = num + len

sliceEval :: (Monad m) => T.Text -> [HiValue] -> ExceptT HiError m HiValue
sliceEval s [HiValueNumber rat1, HiValueNumber rat2] = do
  l <- numToInt rat1
  r <- numToInt rat2
  let left = toSliceIndex l len
      right = toSliceIndex r len
  return $ HiValueString (T.drop left (T.take right s))
  where
    len = T.length s
sliceEval s [left@(HiValueNumber _), HiValueNull] = sliceEval s [left, HiValueNumber (toRational (T.length s))]
sliceEval s [HiValueNull, right@(HiValueNumber _)] = sliceEval s [HiValueNumber 0, right]
sliceEval s [HiValueNull, HiValueNull] = return $ HiValueString s
sliceEval _ [_, _] = throwError HiErrorInvalidArgument
sliceEval s [HiValueNumber rat] = do
  n <- numToInt rat
  let res = T.take 1 (T.drop n s)
  if n >= 0
    then
      ( if T.length res == 0 then return HiValueNull else return $ HiValueString res
      )
    else return HiValueNull
sliceEval _ [_] = throwError HiErrorInvalidArgument
sliceEval _ _ = throwError HiErrorArityMismatch

eval' :: (Monad m) => HiExpr -> ExceptT HiError m HiValue
eval' (HiExprValue v) = return v
eval' (HiExprApply f xs) = do
  f' <- eval' f
  case f' of
    HiValueFunction HiFunIf -> ifEval xs
    HiValueFunction op -> do
      xs' <- mapM eval' xs
      ( case op of
          HiFunAdd -> addEval
          HiFunSub -> subEval
          HiFunMul -> mulEval
          HiFunDiv -> divEval
          HiFunAnd -> andEval
          HiFunOr -> orEval
          HiFunNot -> notEval
          HiFunLessThan -> comparisonEval (<)
          HiFunGreaterThan -> comparisonEval (>)
          HiFunEquals -> comparisonEval (==)
          HiFunNotLessThan -> comparisonEval (>=)
          HiFunNotGreaterThan -> comparisonEval (<=)
          HiFunNotEquals -> comparisonEval (/=)
          HiFunLength -> lengthEval
          HiFunToUpper -> stringToStringEval T.toUpper
          HiFunToLower -> stringToStringEval T.toLower
          HiFunReverse -> stringToStringEval T.reverse
          HiFunTrim -> stringToStringEval T.strip
        )
        xs'
    HiValueString s -> do
      xs' <- mapM eval' xs
      sliceEval s xs'
    _ -> throwError HiErrorInvalidFunction
{-# LANGUAGE LambdaCase #-}

module HW5.Evaluator (eval) where

import Control.Monad.Except
import Control.Monad.Identity
import HW5.Base

eval :: (Monad m) => HiExpr -> m (Either HiError HiValue)
eval = return . runIdentity . runExceptT . eval'

binaryNumEval :: (Monad m) => (Rational -> Rational -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
binaryNumEval func [HiValueNumber a, HiValueNumber b] = func a b
binaryNumEval _ [_, _] = throwError HiErrorInvalidArgument
binaryNumEval _ _ = throwError HiErrorArityMismatch

addEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
addEval = binaryNumEval (\a b -> return $ HiValueNumber (a + b))

subEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
subEval = binaryNumEval (\a b -> return $ HiValueNumber (a - b))

mulEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
mulEval = binaryNumEval (\a b -> return $ HiValueNumber (a * b))

divEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
divEval = binaryNumEval (\a b -> if b == 0 then throwError HiErrorDivideByZero else return $ HiValueNumber (a / b))

binaryBoolEval :: (Monad m) => (Bool -> Bool -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
binaryBoolEval f [HiValueBool a, HiValueBool b] = return $ HiValueBool (f a b)
binaryBoolEval _ [_, _] = throwError HiErrorInvalidArgument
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

eval' :: (Monad m) => HiExpr -> ExceptT HiError m HiValue
eval' (HiExprValue v) = return v
eval' (HiExprApply f xs) = do
  f' <- eval' f
  case f' of
    HiValueFunction HiFunIf -> ifEval xs
    HiValueFunction op -> do
      xs' <- mapM eval' xs
      case op of
        HiFunAdd -> addEval xs'
        HiFunSub -> subEval xs'
        HiFunMul -> mulEval xs'
        HiFunDiv -> divEval xs'
        HiFunAnd -> andEval xs'
        HiFunOr -> orEval xs'
        HiFunNot -> notEval xs'
        HiFunLessThan -> comparisonEval (<) xs'
        HiFunGreaterThan -> comparisonEval (>) xs'
        HiFunEquals -> comparisonEval (==) xs'
        HiFunNotLessThan -> comparisonEval (>=) xs'
        HiFunNotGreaterThan -> comparisonEval (<=) xs'
        HiFunNotEquals -> comparisonEval (/=) xs'
    _ -> throwError HiErrorInvalidFunction
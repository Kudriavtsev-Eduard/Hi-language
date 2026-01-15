{-# LANGUAGE LambdaCase #-}

module HW5.Evaluator (eval) where

import Control.Monad.Except
import Control.Monad.Identity
import HW5.Base

eval :: (Monad m) => HiExpr -> m (Either HiError HiValue)
eval = return . runIdentity . runExceptT . eval'

boolToRational :: Bool -> Rational
boolToRational True = 1
boolToRational _ = 0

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

booleanEval :: (Monad m) => Bool -> Bool -> (Rational -> Rational -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
booleanEval _ _ inner [HiValueBool a, HiValueBool b] = return $ HiValueBool (inner (boolToRational a) (boolToRational b))
booleanEval _ _ inner [HiValueNumber a, HiValueNumber b] = return $ HiValueBool (inner a b)
booleanEval interB _ _ [HiValueBool _, HiValueNumber _] = return $ HiValueBool interB
booleanEval _ interN _ [HiValueNumber _, HiValueBool _] = return $ HiValueBool interN
booleanEval _ _ _ [_, _] = throwError HiErrorInvalidArgument
booleanEval _ _ _ _ = throwError HiErrorArityMismatch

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
        HiFunLessThan -> booleanEval True False (<) xs'
        HiFunGreaterThan -> booleanEval False True (>) xs'
        HiFunEquals -> booleanEval False False (==) xs'
        HiFunNotLessThan -> booleanEval False True (>=) xs'
        HiFunNotGreaterThan -> booleanEval True False (<=) xs'
        HiFunNotEquals -> booleanEval True True (/=) xs'
    _ -> throwError HiErrorInvalidFunction
module HW5.Evaluator (eval) where

import Control.Monad.Except
import Control.Monad.Identity
import HW5.Base

eval :: (Monad m) => HiExpr -> m (Either HiError HiValue)
eval = return . runIdentity . runExceptT . eval'

boolToRational :: Bool -> Rational
boolToRational True = 1
boolToRational _ = 0

booleanEval :: (Monad m) => Bool -> Bool -> (Rational -> Rational -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
booleanEval _ _ inner [HiValueBool a, HiValueBool b] = return $ HiValueBool (inner (boolToRational a) (boolToRational b))
booleanEval _ _ inner [HiValueNumber a, HiValueNumber b] = return $ HiValueBool (inner a b)
booleanEval interB _ _ [HiValueBool _, HiValueNumber _] = return $ HiValueBool interB
booleanEval _ interN _ [HiValueNumber _, HiValueBool _] = return $ HiValueBool interN
booleanEval _ _ _ _ = throwError HiErrorInvalidArgument

eval' :: (Monad m) => HiExpr -> ExceptT HiError m HiValue
eval' (HiExprValue v) = return v
eval' (HiExprApply f xs) = do
  f' <- eval' f
  xs' <- mapM eval' xs
  case f' of
    HiValueFunction op ->
      case (op, xs') of
        (HiFunAdd, [HiValueNumber a, HiValueNumber b]) -> return $ HiValueNumber (a + b)
        (HiFunSub, [HiValueNumber a, HiValueNumber b]) -> return $ HiValueNumber (a - b)
        (HiFunMul, [HiValueNumber a, HiValueNumber b]) -> return $ HiValueNumber (a * b)
        (HiFunDiv, [HiValueNumber a, HiValueNumber b]) ->
          if b == 0 then throwError HiErrorDivideByZero else return $ HiValueNumber (a / b)
        (HiFunAnd, [HiValueBool a, HiValueBool b]) -> return $ HiValueBool (a && b)
        (HiFunOr, [HiValueBool a, HiValueBool b]) -> return $ HiValueBool (a || b)
        (HiFunNot, [HiValueBool a]) -> return $ HiValueBool (not a)
        (HiFunLessThan, a) -> booleanEval True False (<) a
        (HiFunGreaterThan, a) -> booleanEval False True (>) a
        (HiFunEquals, a) -> booleanEval False False (==) a
        (HiFunNotLessThan, a) -> booleanEval False True (>=) a
        (HiFunNotGreaterThan, a) -> booleanEval True False (<=) a
        (HiFunNotEquals, a) -> booleanEval True True (!=) a
        (HiFunIf, [HiValueBool cond, a, b]) -> return (if cond then a else b)
        _ -> throwError HiErrorInvalidArgument
    _ -> throwError HiErrorInvalidFunction
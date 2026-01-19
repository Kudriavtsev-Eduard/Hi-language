{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module HW5.Evaluator (eval) where

import Codec.Compression.Zlib (CompressParams (..), bestCompression, compressWith, decompress, defaultCompressParams)
import Codec.Serialise (deserialise, serialise)
import Control.Monad.Except
import Control.Monad.Trans.Class (lift)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (fromStrict, toStrict)
import Data.Foldable (toList)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Ratio
import Data.Semigroup
import Data.Sequence
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time.Clock
import Data.Word (Word8)
import HW5.Base
import Text.Read (readMaybe)
import Prelude hiding (drop, length, lookup, reverse, take)

eval :: (HiMonad m) => HiExpr -> m (Either HiError HiValue)
eval = runExceptT . eval'

toValueNumber :: (Monad m) => HiValue -> ExceptT HiError m HiValue
toValueNumber num@(HiValueNumber _) = return num
toValueNumber _ = throwError HiErrorInvalidArgument

binaryNumEval :: (Monad m) => (Rational -> Rational -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
binaryNumEval func [HiValueNumber a, HiValueNumber b] = func a b
binaryNumEval f [a, b] = do
  aNum <- toValueNumber a
  bNum <- toValueNumber b
  binaryNumEval f [aNum, bNum]
binaryNumEval _ _ = throwError HiErrorArityMismatch

addEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
addEval [HiValueTime time, HiValueNumber d] = return $ HiValueTime (addUTCTime (fromRational d) time)
addEval [HiValueBytes bStr1, HiValueBytes bStr2] = return $ HiValueBytes (BS.append bStr1 bStr2)
addEval [HiValueList lst1, HiValueList lst2] = return $ HiValueList (lst1 >< lst2)
addEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, s2])
addEval args = binaryNumEval (\a b -> return $ HiValueNumber (a + b)) args

subEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
subEval [HiValueTime first, HiValueTime second] = return $ HiValueNumber $ toRational (diffUTCTime first second)
subEval args = binaryNumEval (\a b -> return $ HiValueNumber (a - b)) args

numToInt :: (Monad m) => Rational -> ExceptT HiError m Int
numToInt num
  | denominator num == 1 = return $ fromIntegral (numerator num)
  | otherwise = throwError HiErrorInvalidArgument

mulEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
mulEval [HiValueBytes bts, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueBytes (stimes n bts)
mulEval [HiValueList lst, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueList (stimes n lst)
mulEval [HiValueString s, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueString (T.replicate n s)
mulEval args = binaryNumEval (\a b -> return $ HiValueNumber (a * b)) args

divEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
divEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, T.pack "/", s2])
divEval args = binaryNumEval (\a b -> if b == 0 then throwError HiErrorDivideByZero else return $ HiValueNumber (a / b)) args

andEval :: (HiMonad m) => [HiExpr] -> ExceptT HiError m HiValue
andEval [first, second] = do
  fstEvaluated <- eval' first
  case fstEvaluated of
    res@(HiValueBool False) -> return res
    res@HiValueNull -> return res
    _ -> eval' second
andEval _ = throwError HiErrorArityMismatch

orEval :: (HiMonad m) => [HiExpr] -> ExceptT HiError m HiValue
orEval [first, second] = do
  fstEvaluated <- eval' first
  case fstEvaluated of
    (HiValueBool False) -> eval' second
    HiValueNull -> eval' second
    res -> return res
orEval _ = throwError HiErrorArityMismatch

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

ifEval :: (HiMonad m) => [HiExpr] -> ExceptT HiError m HiValue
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
lengthEval [HiValueList lst] = return $ (HiValueNumber . toRational . length) lst
lengthEval [HiValueBytes lst] = return $ (HiValueNumber . toRational . BS.length) lst
lengthEval a = stringOpEval (HiValueNumber . toRational . T.length) a

reverseEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
reverseEval [HiValueList lst] = return $ HiValueList $ reverse lst
reverseEval [HiValueBytes lst] = return $ HiValueBytes $ BS.reverse lst
reverseEval a = stringToStringEval T.reverse a

toSliceIndex :: Int -> Int -> Int
toSliceIndex num len
  | num >= 0 = num
  | num + len < 0 = len + 1
  | otherwise = num + len

sliceTextEval :: (Monad m) => T.Text -> [HiValue] -> ExceptT HiError m HiValue
sliceTextEval s [HiValueNumber rat1, HiValueNumber rat2] = do
  l <- numToInt rat1
  r <- numToInt rat2
  let left = toSliceIndex l len
      right = toSliceIndex r len
  return $ HiValueString (T.drop left (T.take right s))
  where
    len = T.length s
sliceTextEval s [left@(HiValueNumber _), HiValueNull] = sliceTextEval s [left, HiValueNumber (toRational (T.length s))]
sliceTextEval s [HiValueNull, right@(HiValueNumber _)] = sliceTextEval s [HiValueNumber 0, right]
sliceTextEval s [HiValueNull, HiValueNull] = return $ HiValueString s
sliceTextEval _ [_, _] = throwError HiErrorInvalidArgument
sliceTextEval s [HiValueNumber rat] = do
  n <- numToInt rat
  let res = T.take 1 (T.drop n s)
  if n >= 0
    then
      ( if T.length res == 0 then return HiValueNull else return $ HiValueString res
      )
    else return HiValueNull
sliceTextEval _ [_] = throwError HiErrorInvalidArgument
sliceTextEval _ _ = throwError HiErrorArityMismatch

sliceListEval :: (Monad m) => Seq HiValue -> [HiValue] -> ExceptT HiError m HiValue
sliceListEval s [HiValueNumber rat1, HiValueNumber rat2] = do
  l <- numToInt rat1
  r <- numToInt rat2
  let left = toSliceIndex l len
      right = toSliceIndex r len
  return $ HiValueList (drop left (take right s))
  where
    len = length s
sliceListEval s [left@(HiValueNumber _), HiValueNull] = sliceListEval s [left, HiValueNumber (toRational (length s))]
sliceListEval s [HiValueNull, right@(HiValueNumber _)] = sliceListEval s [HiValueNumber 0, right]
sliceListEval s [HiValueNull, HiValueNull] = return $ HiValueList s
sliceListEval _ [_, _] = throwError HiErrorInvalidArgument
sliceListEval s [HiValueNumber rat] = do
  n <- numToInt rat
  return $ fromMaybe HiValueNull (lookup n s)
sliceListEval _ [_] = throwError HiErrorInvalidArgument
sliceListEval _ _ = throwError HiErrorArityMismatch

extractSeq :: (Monad m) => HiValue -> ExceptT HiError m (Seq HiValue)
extractSeq (HiValueList lst) = return lst
extractSeq _ = throwError HiErrorInvalidArgument

sliceBytesEval :: (Monad m) => HiValue -> [HiValue] -> ExceptT HiError m HiValue
sliceBytesEval bStr [left, right] = do
  unpacked <- unpackBytesEval [bStr]
  extracted <- extractSeq unpacked
  sliced <- sliceListEval extracted [left, right]
  packBytesEval [sliced]
sliceBytesEval bStr [ind] = do
  unpacked <- unpackBytesEval [bStr]
  extracted <- extractSeq unpacked
  sliceListEval extracted [ind]
sliceBytesEval _ _ = throwError HiErrorArityMismatch

listEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
listEval args = return $ HiValueList $ fromList args

rangeEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
rangeEval [HiValueNumber left, HiValueNumber right] =
  return $
    HiValueList (if left < right then fmap HiValueNumber (rangeEval' (left <| Empty) right) else Empty)
rangeEval [_, _] = throwError HiErrorInvalidArgument
rangeEval _ = throwError HiErrorArityMismatch

rangeEval' :: Seq Rational -> Rational -> Seq Rational
rangeEval' cur@(_ :|> lst) end
  | lst + 1 <= end = rangeEval' (cur |> (lst + 1)) end
  | otherwise = cur
rangeEval' _ end = end <| Empty

foldEval' :: (HiMonad m) => HiFun -> HiValue -> Seq HiValue -> ExceptT HiError m HiValue
foldEval' _ acc Empty = return acc
foldEval' f acc (cur :<| rest) = do
  evaluated <- applicationEval (HiExprValue (HiValueFunction f)) [HiExprValue acc, HiExprValue cur]
  foldEval' f evaluated rest

foldEval :: (HiMonad m) => [HiValue] -> ExceptT HiError m HiValue
foldEval [HiValueFunction HiFunNot, _] = throwError HiErrorInvalidArgument
foldEval [HiValueFunction HiFunIf, _] = throwError HiErrorInvalidArgument
foldEval [HiValueFunction f, HiValueList (first :<| rest)] = foldEval' f first rest
foldEval [_, _] = throwError HiErrorInvalidArgument
foldEval _ = throwError HiErrorArityMismatch

numToWord8 :: (Monad m) => HiValue -> ExceptT HiError m Word8
numToWord8 (HiValueNumber num) = do
  n <- numToInt num
  if n > 255 || n < 0 then throwError HiErrorInvalidArgument else return $ fromIntegral n
numToWord8 _ = throwError HiErrorInvalidArgument

packBytesEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
packBytesEval [HiValueList lst] = do
  converted <- mapM numToWord8 lst
  return $ HiValueBytes $ BS.pack (toList converted)
packBytesEval [_] = throwError HiErrorInvalidArgument
packBytesEval _ = throwError HiErrorArityMismatch

unpackBytesEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
unpackBytesEval [HiValueBytes bStr] = return $ HiValueList $ fmap (HiValueNumber . toRational) (fromList $ BS.unpack bStr)
unpackBytesEval [_] = throwError HiErrorInvalidArgument
unpackBytesEval _ = throwError HiErrorArityMismatch

encodeUtf8Eval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
encodeUtf8Eval [HiValueString str] = return $ HiValueBytes (encodeUtf8 str)
encodeUtf8Eval [_] = throwError HiErrorInvalidArgument
encodeUtf8Eval _ = throwError HiErrorArityMismatch

decodeUtf8Eval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
decodeUtf8Eval [HiValueBytes bStr] = case decodeUtf8' bStr of
  Right txt -> return $ HiValueString txt
  Left _ -> return HiValueNull
decodeUtf8Eval [_] = throwError HiErrorInvalidArgument
decodeUtf8Eval _ = throwError HiErrorArityMismatch

zipEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
zipEval [HiValueBytes bStr] = return $ HiValueBytes $ toStrict (compressWith defaultCompressParams {compressLevel = bestCompression} (fromStrict bStr))
zipEval [_] = throwError HiErrorInvalidArgument
zipEval _ = throwError HiErrorArityMismatch

unzipEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
unzipEval [HiValueBytes bStr] = return $ HiValueBytes $ toStrict (decompress (fromStrict bStr))
unzipEval [_] = throwError HiErrorInvalidArgument
unzipEval _ = throwError HiErrorArityMismatch

serialiseEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
serialiseEval [value] = return $ HiValueBytes $ toStrict (serialise value)
serialiseEval _ = throwError HiErrorArityMismatch

deserialiseEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
deserialiseEval [HiValueBytes bStr] = return $ deserialise (fromStrict bStr)
deserialiseEval [_] = throwError HiErrorInvalidArgument
deserialiseEval _ = throwError HiErrorArityMismatch

readEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
readEval [HiValueString path] = return $ HiValueAction (HiActionRead (T.unpack path))
readEval [_] = throwError HiErrorInvalidArgument
readEval _ = throwError HiErrorArityMismatch

writeEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
writeEval [HiValueString path, HiValueString txt] =
  return $
    HiValueAction
      (HiActionWrite (T.unpack path) (encodeUtf8 txt))
writeEval [_, _] = throwError HiErrorInvalidArgument
writeEval _ = throwError HiErrorArityMismatch

mkdirEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
mkdirEval [HiValueString name] = return $ HiValueAction (HiActionMkDir (T.unpack name))
mkdirEval [_] = throwError HiErrorInvalidArgument
mkdirEval _ = throwError HiErrorArityMismatch

cdEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
cdEval [HiValueString name] = return $ HiValueAction (HiActionChDir (T.unpack name))
cdEval [_] = throwError HiErrorInvalidArgument
cdEval _ = throwError HiErrorArityMismatch

parseTimeEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
parseTimeEval [HiValueString str] = return $ maybe HiValueNull HiValueTime (readMaybe $ T.unpack str)
parseTimeEval [_] = throwError HiErrorInvalidArgument
parseTimeEval _ = throwError HiErrorArityMismatch

randEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
randEval [HiValueNumber left, HiValueNumber right] = do
  leftNum <- numToInt left
  rightNum <- numToInt right
  return $ HiValueAction (HiActionRand leftNum rightNum)
randEval [_, _] = throwError HiErrorInvalidArgument
randEval _ = throwError HiErrorArityMismatch

echoEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
echoEval [HiValueString str] = return $ HiValueAction (HiActionEcho str)
echoEval _ = throwError HiErrorArityMismatch

mapOpEval :: (Monad m) => (M.Map HiValue HiValue -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
mapOpEval f [HiValueDict m] = f m
mapOpEval _ [_] = throwError HiErrorInvalidArgument
mapOpEval _ _ = throwError HiErrorArityMismatch

keysEval' :: (Monad m) => M.Map HiValue HiValue -> ExceptT HiError m HiValue
keysEval' m = return $ HiValueList (fromList $ M.keys m)

valuesEval' :: (Monad m) => M.Map HiValue HiValue -> ExceptT HiError m HiValue
valuesEval' m = return $ HiValueList (fromList $ M.elems m)

countEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
countEval [HiValueString str] = countEval' (\c -> HiValueString $ T.pack [c]) (T.unpack str)
countEval [HiValueList lst] = countEval' id lst
countEval [HiValueBytes bts] = countEval' (HiValueNumber . toRational) (BS.unpack bts)
countEval [_] = throwError HiErrorInvalidArgument
countEval _ = throwError HiErrorArityMismatch

countEval' :: (Monad m, Foldable t) => (a -> HiValue) -> t a -> ExceptT HiError m HiValue
countEval' f lst =
  return $
    HiValueDict $
      fmap HiValueNumber (foldl (\m c -> M.insertWith (+) (f c) 1 m) M.empty lst)

invertEval' :: (Monad m) => M.Map HiValue HiValue -> ExceptT HiError m HiValue
invertEval' m =
  return $
    HiValueDict $
      fmap (HiValueList . fromList) (M.foldlWithKey (\acc k v -> M.insertWith (++) v [k] acc) M.empty m)

dictEval :: (Monad m) => M.Map HiValue HiValue -> [HiValue] -> ExceptT HiError m HiValue
dictEval m [value] = case M.lookup value m of
  Just res -> return res
  Nothing -> return HiValueNull
dictEval _ _ = throwError HiErrorArityMismatch

applicationEval :: (HiMonad m) => HiExpr -> [HiExpr] -> ExceptT HiError m HiValue
applicationEval f xs = do
  f' <- eval' f
  case f' of
    HiValueFunction HiFunIf -> ifEval xs
    HiValueFunction HiFunAnd -> andEval xs
    HiValueFunction HiFunOr -> orEval xs
    HiValueFunction op -> do
      xs' <- mapM eval' xs
      ( case op of
          HiFunAdd -> addEval
          HiFunSub -> subEval
          HiFunMul -> mulEval
          HiFunDiv -> divEval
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
          HiFunReverse -> reverseEval
          HiFunTrim -> stringToStringEval T.strip
          HiFunList -> listEval
          HiFunRange -> rangeEval
          HiFunFold -> foldEval
          HiFunPackBytes -> packBytesEval
          HiFunUnpackBytes -> unpackBytesEval
          HiFunEncodeUtf8 -> encodeUtf8Eval
          HiFunDecodeUtf8 -> decodeUtf8Eval
          HiFunZip -> zipEval
          HiFunUnzip -> unzipEval
          HiFunSerialise -> serialiseEval
          HiFunDeserialise -> deserialiseEval
          HiFunRead -> readEval
          HiFunWrite -> writeEval
          HiFunMkDir -> mkdirEval
          HiFunChDir -> cdEval
          HiFunParseTime -> parseTimeEval
          HiFunRand -> randEval
          HiFunEcho -> echoEval
          HiFunKeys -> mapOpEval keysEval'
          HiFunValues -> mapOpEval valuesEval'
          HiFunCount -> countEval
          HiFunInvert -> mapOpEval invertEval'
        )
        xs'
    HiValueString s -> do
      xs' <- mapM eval' xs
      sliceTextEval s xs'
    HiValueList lst -> do
      xs' <- mapM eval' xs
      sliceListEval lst xs'
    bts@(HiValueBytes _) -> do
      xs' <- mapM eval' xs
      sliceBytesEval bts xs'
    HiValueDict m -> do
      xs' <- mapM eval' xs
      dictEval m xs'
    _ -> throwError HiErrorInvalidFunction

evalTuple :: (HiMonad m) => (HiExpr, HiExpr) -> ExceptT HiError m (HiValue, HiValue)
evalTuple (expr1, expr2) = do
  first <- eval' expr1
  second <- eval' expr2
  return (first, second)

eval' :: (HiMonad m) => HiExpr -> ExceptT HiError m HiValue
eval' (HiExprValue v) = return v
eval' (HiExprApply f xs) = applicationEval f xs
eval' (HiExprDict exprs) = do
  evaluated <- mapM evalTuple exprs
  return $ HiValueDict $ M.fromList evaluated
eval' (HiExprRun expr) = do
  evaluated <- eval' expr
  case evaluated of
    (HiValueAction action) -> lift (runAction action)
    _ -> throwError HiErrorInvalidArgument
{-# LANGUAGE ImportQualifiedPost #-}

module HW5.Action (HiPermission (..), PermissionException (..), HIO (..), liftIO, ask) where

import Control.Exception
import Data.ByteString qualified as BS
import Data.Functor
import Data.Sequence qualified as S
import Data.Set
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8')
import Data.Time.Clock (getCurrentTime)
import HW5.Base
import System.Directory
import System.Random (randomRIO)

data HiPermission
  = AllowRead
  | AllowWrite
  | AllowTime
  deriving (Show, Eq, Ord)

newtype PermissionException
  = PermissionRequired HiPermission
  deriving (Show)

instance Exception PermissionException

newtype HIO a = HIO {runHIO :: Set HiPermission -> IO a}

instance Functor HIO where
  fmap f fa = HIO {runHIO = fmap f . runHIO fa}

instance Applicative HIO where
  pure a = HIO {runHIO = const (pure a)}
  fa <*> fb = HIO {runHIO = \permissions -> runHIO fa permissions >>= (\f -> fmap f (runHIO fb permissions))}

instance Monad HIO where
  fa >>= f = HIO {runHIO = \permissions -> runHIO fa permissions >>= (\v -> runHIO (f v) permissions)}

liftIO :: IO a -> HIO a
liftIO ioa = HIO {runHIO = const ioa}

ask :: HIO (Set HiPermission)
ask = HIO {runHIO = pure}

withRequiredPermission :: HiPermission -> IO a -> HIO a
withRequiredPermission requiredPermission fa = do
  permissions <- ask
  liftIO (if member requiredPermission permissions then fa else throwIO (PermissionRequired requiredPermission))

withWrite :: IO a -> HIO a
withWrite = withRequiredPermission AllowWrite

withRead :: IO a -> HIO a
withRead = withRequiredPermission AllowRead

withTime :: IO a -> HIO a
withTime = withRequiredPermission AllowTime

toHiString :: String -> HiValue
toHiString = HiValueString . T.pack

getDirContents :: FilePath -> IO HiValue
getDirContents path = do
  contents <- listDirectory path
  return $ HiValueList (S.fromList (fmap toHiString contents))

getFileContents :: FilePath -> IO HiValue
getFileContents path = do
  bytes <- BS.readFile path
  case decodeUtf8' bytes of
    Right txt -> return $ HiValueString txt
    Left _ -> return $ HiValueBytes bytes

instance HiMonad HIO where
  runAction (HiActionMkDir path) = withWrite (createDirectory path) $> HiValueNull
  runAction (HiActionWrite path bytes) = withWrite (BS.writeFile path bytes) $> HiValueNull
  runAction (HiActionEcho str) = withWrite (putStrLn $ T.unpack str) $> HiValueNull
  runAction (HiActionChDir path) = withRead (setCurrentDirectory path) $> HiValueNull
  runAction HiActionCwd = withRead (fmap toHiString getCurrentDirectory)
  runAction (HiActionRead path) =
    withRead
      ( doesDirectoryExist path
          >>= (\exists -> (if exists then getDirContents else getFileContents) path)
      )
  runAction HiActionNow = withTime (fmap HiValueTime getCurrentTime)
  runAction (HiActionRand left right) = liftIO $ fmap (HiValueNumber . toRational) (randomRIO (left, right))

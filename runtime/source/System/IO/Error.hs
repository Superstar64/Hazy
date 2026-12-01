module System.IO.Error where

import Hazy.Helper (placeholder)
import System.IO

data IOError

instance Show IOError where
  showsPrec = placeholder

instance Eq IOError where
  (==) = placeholder

userError :: String -> IOError
userError = placeholder

mkIOError :: IOErrorType -> String -> Maybe Handle -> Maybe FilePath -> IOError
mkIOError = placeholder

annotateIOError :: IOError -> String -> Maybe Handle -> Maybe FilePath -> IOError
annotateIOError = placeholder

isAlreadyExistsError :: IOError -> Bool
isAlreadyExistsError = placeholder

isDoesNotExistError :: IOError -> Bool
isDoesNotExistError = placeholder

isAlreadyInUseError :: IOError -> Bool
isAlreadyInUseError = placeholder

isFullError :: IOError -> Bool
isFullError = placeholder

isEOFError :: IOError -> Bool
isEOFError = placeholder

isIllegalOperation :: IOError -> Bool
isIllegalOperation = placeholder

isPermissionError :: IOError -> Bool
isPermissionError = placeholder

isUserError :: IOError -> Bool
isUserError = placeholder

isResourceVanishedError :: IOError -> Bool
isResourceVanishedError = placeholder

ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType = placeholder

ioeGetLocation :: IOError -> String
ioeGetLocation = placeholder

ioeGetErrorString :: IOError -> String
ioeGetErrorString = placeholder

ioeGetHandle :: IOError -> Maybe Handle
ioeGetHandle = placeholder

ioeGetFileName :: IOError -> Maybe FilePath
ioeGetFileName = placeholder

ioeSetErrorType :: IOError -> IOErrorType -> IOError
ioeSetErrorType = placeholder

ioeSetErrorString :: IOError -> String -> IOError
ioeSetErrorString = placeholder

ioeSetLocation :: IOError -> String -> IOError
ioeSetLocation = placeholder

ioeSetHandle :: IOError -> Handle -> IOError
ioeSetHandle = placeholder

ioeSetFileName :: IOError -> FilePath -> IOError
ioeSetFileName = placeholder

data IOErrorType

alreadyExistsErrorType :: IOErrorType
alreadyExistsErrorType = placeholder

doesNotExistErrorType :: IOErrorType
doesNotExistErrorType = placeholder

alreadyInUseErrorType :: IOErrorType
alreadyInUseErrorType = placeholder

fullErrorType :: IOErrorType
fullErrorType = placeholder

eofErrorType :: IOErrorType
eofErrorType = placeholder

illegalOperationErrorType :: IOErrorType
illegalOperationErrorType = placeholder

permissionErrorType :: IOErrorType
permissionErrorType = placeholder

userErrorType :: IOErrorType
userErrorType = placeholder

resourceVanishedErrorType :: IOErrorType
resourceVanishedErrorType = placeholder

isAlreadyExistsErrorType :: IOErrorType -> Bool
isAlreadyExistsErrorType = placeholder

isDoesNotExistErrorType :: IOErrorType -> Bool
isDoesNotExistErrorType = placeholder

isAlreadyInUseErrorType :: IOErrorType -> Bool
isAlreadyInUseErrorType = placeholder

isFullErrorType :: IOErrorType -> Bool
isFullErrorType = placeholder

isEOFErrorType :: IOErrorType -> Bool
isEOFErrorType = placeholder

isIllegalOperationErrorType :: IOErrorType -> Bool
isIllegalOperationErrorType = placeholder

isPermissionErrorType :: IOErrorType -> Bool
isPermissionErrorType = placeholder

isUserErrorType :: IOErrorType -> Bool
isUserErrorType = placeholder

isResourceVanishedErrorType :: IOErrorType -> Bool
isResourceVanishedErrorType = placeholder

ioError :: IOError -> IO a
ioError = placeholder

catchIOError :: IO a -> (IOError -> IO a) -> IO a
catchIOError = placeholder

tryIOError :: IO a -> IO (Either IOError a)
tryIOError = placeholder

modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError = placeholder

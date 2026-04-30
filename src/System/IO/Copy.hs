{-# LANGUAGE CPP #-}
-- Cross-platform copy-on-write file semantics.
module System.IO.Copy where
import Foreign.C.Types
import System.IO (Handle, IOMode(..), openFile)
import Foreign.C.Error (getErrno, eBADF, eFAULT, eNOTTY, eTXTBSY, eISDIR, eXDEV, eOPNOTSUPP, ePERM, eINVAL, Errno(..), errnoToIOError)
import System.Posix.Types (Fd(..))
import System.Posix.IO (handleToFd, closeFd)
import System.Directory.Internal (copyHandleData)
import Control.Exception (throwIO)
import Foreign.Ptr (Ptr, nullPtr)

#if defined(mingw32_HOST_OS)
# if defined(i386_HOST_ARCH)
#  define WINDOWS_CCONV stdcall
# elif defined(x86_64_HOST_ARCH)
#  define WINDOWS_CCONV ccall
# endif
#endif

-- | True if the function should fallback on non-copy-on-write semantics if copy-on-write is not possible.
type CopyFallback = Bool

-- | Copy data from one handle to the other hopefully using copy-on-write semantics, but fallback to generic copy if copy-on-write fails.
copyHandle :: CopyFallback -> Handle -> Handle -> IO (Either CopyError ())
copyHandle fallback source dest = do
  sourceFd <- handleToFd source
  destFd <- handleToFd dest
  ret <- ficlone destFd sourceFd
  errno <- getErrno
  let convertError errno'
        | errno' `elem` [eBADF, ePERM, eTXTBSY] =
          InvalidFileDescriptorError errno'
      convertError errno'
        | errno' `elem` [eXDEV] =
          CrossFSWriteError errno'
      convertError errno'
        | errno' `elem` [eINVAL, eISDIR, eOPNOTSUPP] =
          NotSupportedError errno'
      convertError errno' =
        InvalidFileDescriptorError errno'
      cleanup = do
        closeFd sourceFd
        closeFd destFd
  if ret /= 0 then do
    if fallback then do
      if errno `elem` [eBADF, eFAULT, eNOTTY, eTXTBSY, eISDIR, ePERM] then do
        cleanup
        pure (Left (convertError errno))
      else do --EINVAL or EOPNOTSUPP or EXDEV
        copy_file_range sourceFd destFd
        cleanup
        pure (Right ())
    else do
      cleanup
      pure (Left (convertError errno))
  else do
    cleanup
    pure (Right ())

copyFile :: FilePath -> FilePath -> IO ()
copyFile sourcePath destPath = do
  -- call copyHandle on Linux  
  sourceHandle <- openFile sourcePath ReadMode 
  destHandle <- openFile destPath WriteMode 
  res <- copyHandle True sourceHandle destHandle
  case res of
    Left err -> throwIO $ errnoToIOError "copyFile (CoW)" (errnoFromCopyError err) Nothing Nothing

    Right () -> pure ()
  -- call clonefile on Darwin
  -- Windows apparently copies-on-write when available by default with Win32 CopyFile
  
data CopyError =
  CrossFSWriteError Errno |
  InvalidFileDescriptorError Errno |
  NotSupportedError Errno
  deriving (Eq)

instance Show CopyError where
  show e =
    case e of
      CrossFSWriteError (Errno errno) -> "CrossFSWriteError " <> show errno
      InvalidFileDescriptorError (Errno errno) -> "InvalidFileDescriptorError " <> show errno
      NotSupportedError (Errno errno) -> "NotSupportedError " <> show errno

errnoFromCopyError :: CopyError -> Errno
errnoFromCopyError e =
  case e of
    CrossFSWriteError e' -> e'
    InvalidFileDescriptorError e' -> e'
    NotSupportedError e' -> e'

copyFileOnlyIfCopyOnWrite :: FilePath -> FilePath -> IO (Either CopyError ())
copyFileOnlyIfCopyOnWrite sourcePath destPath = do
  sourceHandle <- openFile sourcePath ReadMode 
  destHandle <- openFile destPath WriteMode 
  copyHandle False sourceHandle destHandle
  
-- LINUX ONLY
-- FICLONE ioctl number. Common value for x86_64 Linux (from linux/fs.h):
-- #define FICLONE        _IOW(0x94, 9, int)
-- Encoded here as 0x40049409 (unsigned long)
-- If this doesn't work on your architecture, check <linux/fs.h>.
ficlone_ioctl :: CULong
ficlone_ioctl = 0x40049409

foreign import ccall unsafe "ioctl"
  c_ioctl :: CInt -> CULong -> CInt -> IO CInt

-- wrapper: perform ioctl with fdDst, FICLONE, fdSrc
ficlone :: Fd -> Fd -> IO CInt
ficlone (Fd fdDst) (Fd fdSrc) = do
  -- third arg should be the source fd cast to unsigned long / int as expected by kernel
  let arg = fromIntegral fdSrc :: CInt
  --throwErrnoIfMinus1_ "ioctl(FICLONE)" $
  c_ioctl (fromIntegral fdDst) ficlone_ioctl arg

foreign import ccall unsafe "copy_file_range"
  c_copy_file_range :: CInt -> Ptr CULong -> CInt -> Ptr CULong -> CULong -> CUInt -> IO CULong

copy_file_range :: Fd -> Fd -> IO CULong
copy_file_range (Fd fdSource) (Fd fdDest) =
  c_copy_file_range (fromIntegral fdSource) nullPtr (fromIntegral fdDest) nullPtr maxBound 0

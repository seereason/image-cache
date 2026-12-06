{-# LANGUAGE DeriveLift, InstanceSigs, LambdaCase, OverloadedStrings, PackageImports, RecordWildCards, TemplateHaskell, TupleSections, TypeOperators #-}

module Data.FileCache.ImageIO
  ( -- * Image IO
    MakeByteString(makeByteString)
  , InputOutput(Bytes, Temporary)
  , validateJPG
  , uprightImage'
  , scaleImage'
  , editImage'
  , trimImage'
  , vips_resize
  ) where

import Codec.Picture.Jpg (decodeJpegWithMetadata)
import Codec.Picture.Metadata (Keys(Exif), lookup)
import Codec.Picture.Metadata.Exif (ExifTag(TagOrientation))
import Control.Exception ( IOException, SomeException )
import Control.Lens (preview, _Right, _2, to, _Just)
import Control.Monad.Catch (MonadCatch{-, MonadMask-})
import Control.Monad.Except (ExceptT, MonadError(throwError), runExceptT)
import Control.Monad.Trans (MonadIO(liftIO))
import Data.Generics.Sum (_Ctor)
import qualified Data.ByteString.Lazy as BS ( ByteString, empty, hPutStr, readFile, toStrict )
import Data.Char ( isSpace )
import Data.Default ( def )
import Data.FileCache.CommandError ( CommandInfo(..) )
import Data.FileCache.File (fileExtension)
import Data.FileCache.FileError (FileError(..))
import Data.FileCache.ImageCrop ( ImageCrop(..), Rotation(..) )
import Data.FileCache.ImageKey ( ImageShape(..), FileType(..) )
import Data.FileCache.ImageRect (ImageRect (_imageRectWidth, _imageRectHeight))
import Data.FileCache.LogException ( logException )
import Data.FileCache.Rational (readRationalMaybe)
import Data.ListLike ( StringLike(show) )
import Data.Ratio (approxRational)
import Data.String ( fromString )
import Data.Text as T ( Text, unpack )
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Encoding ( decodeUtf8 )
import qualified SeeReason.Errors as Errors ()
import GHC.Stack (callStack, HasCallStack)
import Language.Haskell.TH.Instances ()
import Network.URI ( URI(..), uriToString )
import Numeric ( showFFloat )
import Prelude hiding (show)
import SeeReason.Errors (ConvertError, fromIO, tryError)
import SeeReason.Log (alog, alogDrop, Priority(INFO))
import System.Directory (createDirectoryIfMissing)
import System.Exit ( ExitCode(..) )
import Text.Read (readMaybe)
import System.IO (Handle, hFlush, hClose)
import System.IO.Temp (emptyTempFile, withSystemTempFile, openTempFile, withTempFile{-, writeTempFile-})
import System.Log.Logger ( Priority(DEBUG, {-INFO,-} ERROR) )
import System.Process ( {-CmdSpec(RawCommand, ShellCommand), cmdspec,-} proc, {-shell, showCommandForUser,-} CreateProcess )
import System.Process.ByteString.Lazy as BS ( readCreateProcessWithExitCode )
import qualified System.Process.ListLike as LL ( ListLikeProcessIO, readCreateProcess, readCreateProcessWithExitCode, showCreateProcessForUser )
import Text.Parsec
    ( Parsec,
      (<|>),
      many,
      parse,
      char,
      digit,
      newline,
      noneOf,
      oneOf,
      satisfy,
      space,
      spaces,
      string,
      many1,
      optionMaybe )
-- import Text.PrettyPrint.HughesPJClass ( text, Pretty(pPrint) )
import SeeReason.Errors as Err ( throwMember, Member, OneOf)

-- | Convert various things to byte strings
class MakeByteString a where
  makeByteString :: (MonadIO m, MonadCatch m, Member FileError e, MonadError (OneOf e) m, ConvertError SomeException (Either SomeException (OneOf e)), HasCallStack) => a -> m BS.ByteString

instance MakeByteString BS.ByteString where
  -- makeByteString :: (Applicative m, HasCallStack) => BS.ByteString -> m BS.ByteString
  makeByteString = pure

instance MakeByteString FilePath where
  -- makeByteString :: (MonadIO m, HasCallStack) => FilePath -> m BS.ByteString
  makeByteString path = fromIO (BS.readFile path)
    where _ = callStack

instance MakeByteString CreateProcess where
  makeByteString cmd = makeByteString (cmd, BS.empty)

instance MakeByteString (CreateProcess, InputOutput) where
  -- makeByteString :: (MonadIO m, Member FileError e, MonadError (OneOf e) m, HasCallStack) => (CreateProcess, InputOutput) -> m BS.ByteString
  makeByteString (cmd, Bytes input) = makeByteString (cmd, input)
  makeByteString (cmd, Temporary path) =
    (makeByteString . (cmd,)) =<< makeByteString path

instance MakeByteString (CreateProcess, BS.ByteString) where
  -- makeByteString :: (MonadIO m, Member FileError e, MonadError (OneOf e) m, HasCallStack) => (CreateProcess, BS.ByteString) -> m BS.ByteString
  makeByteString (cmd, input) = do
    (code, bytes, _err) <- fromIO (readCreateProcessWithExitCode' cmd input)
    case code of
      ExitSuccess -> return bytes
      ExitFailure _ ->
        throwMember $ CommandFailure [StartedFrom "MakeByteString CreateProcess",
                                      CommandCreateProcess cmd,
                                      CommandExitCode code]
    where _ = callStack

instance MakeByteString URI where
  makeByteString uri = do
    let cmd = proc "curl" ["-s", uriToString id uri ""]
    (code, bytes, _err) <-
      fromIO $ readCreateProcessWithExitCode' cmd BS.empty
    case code of
      ExitSuccess -> return bytes
      _ -> throwMember $
                        CommandFailure [StartedFrom "instance MakeByteString URI",
                                        CommandCreateProcess cmd,
                                        CommandExitCode code]

-- * Image IO

-- | Try to create a version of an image with its orientation
-- corrected based on the EXIF orientation flag.  If the image is
-- already upright this will return Nothing.
-- A 'FileError' from 'normalizeOrientationCode' also gives Nothing,
-- but an IO exception, such as exiftran not being installed, is
-- thrown in @m@.
uprightImage' ::
  forall e m. (MonadIO m, MonadCatch m, MonadError e m, ConvertError SomeException (Either SomeException e), HasCallStack)
  => InputOutput
  -> m (Maybe InputOutput)
uprightImage' (Bytes bs) =
  fromIO $ either (\(_ :: FileError) -> Nothing) (Just . Bytes) <$> runExceptT (normalizeOrientationCode bs)
uprightImage' (Temporary path) =
  fromIO (BS.readFile path) >>= uprightImage' . Bytes

-- | Given a bytestring containing a JPEG file, examine the EXIF
-- orientation flag and if it is something other than 1 transform the
-- image into the "normal" orientation and change the orientation flag
-- to 1.  The result is the new bytestring.  If the old bytestring was
-- already normalized, or absolutely anything else goes wrong, the
-- result is a Left.  This means the original bytestring should be used.
--
-- This is an IO operation because it runs jpegtran(1) to perform the
-- transformation on the jpeg image.
--
-- % let lns = (_Right . _2 . to (Codec.Picture.Metadata.lookup (Exif TagOrientation)) . _Just . _Ctor @"ExifShort")
-- % bs <- Data.ByteString.readFile "../happstack-ghcjs/IMAGES/IMG_4705.JPG"
-- % preview lns (decodeJpegWithMetadata bs)
-- Just 6
-- % Right bs' <- runExceptT (normalizeOrientationCode bs)
-- % preview lns (decodeJpegWithMetadata bs')
-- Just 1
normalizeOrientationCode :: BS.ByteString -> ExceptT FileError IO BS.ByteString
normalizeOrientationCode bs = do
  case preview (_Right . _2 . to (Codec.Picture.Metadata.lookup (Exif TagOrientation)) . _Just . _Ctor @"ExifShort") (decodeJpegWithMetadata (BS.toStrict bs)) of
    Just 2 -> transform ["-F"] -- ["-flip", "horizontal"]
    Just 3 -> transform ["-1"] -- ["-rotate", "180"]
    Just 4 -> transform ["-f"] -- ["-flip", "vertical"]
    Just 5 -> transform ["-t"] -- ["-transpose"]
    Just 6 -> transform ["-9"] -- ["-rotate", "90"]
    Just 7 -> transform ["-T"] -- ["-transverse"]
    Just 8 -> transform ["-2"] -- ["-rotate", "270"]
    Just x -> throwError $ fromString @FileError ("Unexpected exif orientation code: " <> show x)
    Nothing -> throwError $ fromString @FileError "Failure parsing exif orientation code"
    where
      transform :: [String] -> ExceptT FileError IO BS.ByteString
      transform args = withSystemTempFile "exiftran" (\path handle -> run args path handle)
      run :: [String] -> FilePath -> Handle -> ExceptT FileError IO BS.ByteString
      run args path handle = do
        liftIO $ BS.hPutStr handle bs
        liftIO $ hFlush handle
        liftIO $ hClose handle
        let cp = proc "exiftran" (["-i"] <> args <> [path])
        (result, _out, err) <- liftIO $ BS.readCreateProcessWithExitCode cp bs
        case result of
          ExitSuccess -> liftIO $ BS.readFile path
          ExitFailure _ -> throwError $ fromString @FileError (show (CommandFailure [CommandErr err, CommandCreateProcess cp, CommandExitCode result]))

data Format = Binary | Gray | Color
data RawOrPlain = Raw | Plain
data Pnmfile = Pnmfile Format RawOrPlain (Integer, Integer, Maybe Integer)

deriving instance Show Format
deriving instance Show RawOrPlain
deriving instance Show Pnmfile

-- | Check whether the outputs of extractbb is valid by comparing it
-- to the output of pnmfile.
validateJPG :: FilePath -> IO (Either FileError (Integer, Integer))
validateJPG path = do
  (_code, bs, _) <- LL.readCreateProcess (proc "jpegtopnm" [path]) mempty :: IO (ExitCode, BS.ByteString, BS.ByteString)
  (_code, s1', _) <- LL.readCreateProcess (proc "pnmfile" []) bs :: IO (ExitCode, BS.ByteString, BS.ByteString)
  let s1 = toStrict (decodeUtf8 s1')
  case parse parsePnmfileOutput path s1 of
    Left _e -> return (Left (UnexpectedPnmfileOutput s1))
    Right (Pnmfile _ _ (w, h, _)) -> do
      (_code, s2, _) <- LL.readCreateProcess (proc "extractbb" ["-O", path]) ("" :: Text) :: IO (ExitCode, Text, Text)
      case parse parseExtractBBOutput path s2 of
        Left _e -> return (Left (ExtractBBFailed path s2))
        Right (ExtractBB (l, t, r, b) _) ->
          if l /= 0 || t /= 0 || r < 1 || b < 1 || r > 1000000 || b > 1000000
          then return (Left (InvalidBoundingBox path s1 s2))
          else return (Right (w, h))

-- | Parse the output of the pnmfile command (based on examination of
-- its C source code.)
parsePnmfileOutput :: Parsec Text () Pnmfile
parsePnmfileOutput = do
      _ <- char 'P'
      format <- (\c -> case c of
                         'B' -> Binary
                         'G' -> Gray
                         'P' -> Color
                         _ -> error "parser failure") <$> oneOf "BGP"
      _ <- string "M "
      rawOrPlain <- (\s -> case s of
                             "plain" -> Plain
                             "raw" -> Raw
                             _ -> error "parser failure") <$> (string "plain" <|> string "raw")
      _ <- string ", "
      w <- many1 (oneOf "-0123456789")
      _ <- string " by "
      h <- many1 (oneOf "-0123456789")
      _ <- spaces
      mv <- optionMaybe (string "maxval " >> many1 digit)
      _ <- newline
      return $ Pnmfile format rawOrPlain (read w, read h, fmap read mv)

data ExtractBB =
    ExtractBB (Integer, Integer, Integer, Integer)
              (Hires, Hires, Hires, Hires)
deriving instance Show ExtractBB

data Hires = Inf | Rational Rational
deriving instance Show Hires

-- | Parse the output of extractbb (based on trial and error.)
parseExtractBBOutput :: Parsec Text () ExtractBB
parseExtractBBOutput = do
  _ <- title
  _ <- creator
  bb <- boundingBox
  hbb <- hiResBoundingBox
  creationDate
  return $ ExtractBB bb hbb
    where
      title :: Parsec Text () String
      title = string "%%Title:" >> spaces >> many (noneOf "\n") >>= \r -> newline >> return r

      creator = string "%%Creator:" >> spaces >> many (noneOf "\n") >> newline

      boundingBox :: Parsec Text () (Integer, Integer, Integer, Integer)
      boundingBox = do
        _ <- string "%%BoundingBox:"
        spaces
        l <- many1 (satisfy (not . isSpace))
        _ <- many1 space
        t <- many1 (satisfy (not . isSpace))
        _ <- many1 space
        r <- many1 (satisfy (not . isSpace))
        _ <- many1 space
        b <- many1 (satisfy (not . isSpace))
        _ <- many newline
        return (read l, read t, read r, read b)

      hiResBoundingBox :: Parsec Text () (Hires, Hires, Hires, Hires)
      hiResBoundingBox = do
        _ <- string "%%HiResBoundingBox:"
        spaces
        (l :: Hires) <- (const Inf <$> string "inf") <|> (many1 (satisfy (not . isSpace)) >>= readRationalMaybe >>= return . Rational)
        _ <- many1 space
        t <- (const Inf <$> string "inf") <|> (many1 (satisfy (not . isSpace)) >>= readRationalMaybe >>= return . Rational)
        _ <- many1 space
        r <- (const Inf <$> string "inf") <|> (many1 (satisfy (not . isSpace)) >>= readRationalMaybe >>= return . Rational)
        _ <- many1 space
        b <- (const Inf <$> string "inf") <|> (many1 (satisfy (not . isSpace)) >>= readRationalMaybe >>= return . Rational)
        _ <- newline
        maybe (fail "") return (pure (l, t, r, b))

      creationDate :: Parsec Text () ()
      creationDate = string "%%CreationDate:" >> many (noneOf "\n") >> newline >> return ()

-- | Run a process and log any exception that it throws.
readCreateProcessWithExitCode' :: LL.ListLikeProcessIO a c => CreateProcess -> a -> IO (ExitCode, a, a)
readCreateProcessWithExitCode' p s =
    $logException ERROR (LL.readCreateProcessWithExitCode p s)

logIOError' :: (MonadIO m, MonadError e m) => m a -> m a
logIOError' io =
  tryError io >>= either (\e -> liftIO ($logException ERROR (pure e)) >> throwError e) return
-- logIOError' = handleError (\e -> liftIO ($logException ERROR (pure e)) >> throwError e)

-- | File processing operations used to only produce a bytestring, now
-- they might also produce a temporary file.
data InputOutput
  = Bytes BS.ByteString
  | Temporary FilePath

instance MakeByteString InputOutput where
  makeByteString (Bytes bs) = makeByteString bs
  makeByteString (Temporary path) = makeByteString path

-- | use vips resize to scale an image.
-- Unfortunately, vips shell bindings do not understand filepath "-", so this is going to have to be rejiggered.
-- Fortunately, vips infers the image formats from the image contents (input) and filename (output) and does the conversion, so the decode/scale/encode of scaleImage isn't necessary.
-- https://www.libvips.org/API/current/using-the-cli.html
-- However, there remains the problem of renaming the file after the checksum has been calculated.  that will have to be dealt with above this module.
-- If we really cared, we might make a libvips C routine that would calculate the checksum, but I suspect that overhead of another process to read the output file,
-- calculate the checksum, and link the new file name would be minimal.

-- | Create a shell command that scales an image.
--
--     > readCreateProcessWithExitCode (vips_resize 0.5 "/home/dsf/Downloads/005832283_00146.jpg" "/tmp/out.jpg") ""
--     (ExitSuccess,"","")
-- | The resized image keeps only the original's colour profile.  vips
-- copies all of its metadata by default, Exif included, and an Exif
-- block giving the original's dimensions and carrying its thumbnail is
-- wrong for the resized image: xdvipdfmx believed it, and drew such an
-- image several times the size LaTeX had made room for -- not even the
-- image itself but, apparently, the thumbnail.  Orientation goes with
-- the Exif, which is harmless: what is scaled is the upright image.
vips_resize :: Double -> FilePath -> FilePath -> CreateProcess
vips_resize sc fin fout = proc "vips" ["resize", fin, fout <> "[keep=icc]", showFFloat (Just 6) sc ""]

-- | Build an image resized by decoding, applying pnmscale, and then
-- re-encoding.  The new image inherits attributes of the old (other
-- than size.)  Note that this always returns a path, but the
-- Temporary wrapper is added to indicate that it is available to be
-- moved to another position.
scaleImage' ::
  forall e.
  (Member FileError e, ConvertError SomeException (Either SomeException (OneOf e)), HasCallStack)
  => FilePath
  -> Double
  -> InputOutput
  -> FileType
  -> ExceptT (OneOf e) IO (Maybe InputOutput)
-- | If the scale factor is within 1% of the original size don't resize.
scaleImage' _ sc _ _ | approxRational (toRational sc) 0.01 == 1 = pure Nothing
scaleImage' _ _ _ PDF = throwMember @_ @e $ CannotScale PDF
scaleImage' _ _ _ CSV = throwMember @_ @e $ CannotScale CSV
scaleImage' _ _ _ Unknown = throwMember @_ @e $ CannotScale Unknown
{-
scaleImage' _tmp sc input typ | False = do
    let decoder = case typ of
                    GIF -> showCommandForUser "giftopnm" ["-"]
                    HEIC -> heifConvert
                    JPEG -> showCommandForUser "jpegtopnm" ["-"]
                    PDF -> error "scaleImage' - Unexpected file type"
                    CSV -> error "scaleImage' - Unexpected file type"
                    PNG -> showCommandForUser "pngtopnm" ["-mix", "-background", "#FFFFFF", "-"]
                    PPM -> showCommandForUser "cat" ["-"]
                    TIFF -> showCommandForUser "tifftopnm" ["-"]
                    Unknown -> error "scaleImage' - Unexpected file type"
        scaler = showCommandForUser "pnmscale" [showFFloat (Just 6) sc ""]
        -- To save space, build a jpeg here rather than the original file type.
        encoder = case typ of
                    GIF -> showCommandForUser {-"ppmtogif"-} "cjpeg" []
                    HEIC -> showCommandForUser "cjpeg" []
                    JPEG -> showCommandForUser "cjpeg" []
                    PDF -> error "scaleImage' - Unexpected file type"
                    CSV -> error "scaleImage' - Unexpected file type"
                    PNG -> showCommandForUser {-"pnmtopng"-} "cjpeg" []
                    PPM -> showCommandForUser {-"cat"-} "cjpeg" []
                    TIFF -> showCommandForUser "cjpeg" []
                    Unknown -> error "scaleImage' - Unexpected file type"
        cmd = intercalate " | " [decoder, scaler, encoder]
    (Just . Bytes) <$> makeByteString (shell cmd, input)
-}
scaleImage' tmp sc input typ = do
  -- handle (\(e :: IOException) -> throwMember e) $ do
    fromIO $ createDirectoryIfMissing True tmp
    alogDrop id DEBUG ("sc=" <> show sc)
    -- Some, maybe a lot of unnecessary reading and writing here.  What
    -- if the bytestring argument was just read from a file?  Or the
    -- bytestring output is going to be immediately written to a file?
    case typ of
      -- Not yet sure this HEIC code works
{-
      HEIC | False ->
        case input of
          -- Save the bytestring and convert from temporary file
          Bytes bytes -> do
            withTempFile tmp "heic.XXXXXXXXXX" $ \heicpath inh -> do
              liftIO $ BS.hPutStr inh bytes >> hFlush inh >> hClose inh
              scaleImage' tmp sc (Temporary heicpath) typ
          -- Convert the heic file to a jpg and then scale that
          Temporary heicpath -> do
            withTempFile tmp "output.XXXXXXXXXX.jpg" $ \outpath _ -> do
              let cmd = proc "heif-convert" [heicpath, outpath]
              liftIO (readCreateProcessWithExitCode cmd "") >>= \case
                (ExitFailure n, _, _) -> error (showCommandForUser cmd <> " -> " <> show n <> "\n  out=" <> show out <> "\n  err=" <> show err)
                (ExitSuccess, _, _) -> pure ()
              scaleImage' tmp sc (Temporary outpath) JPEG
-}
      _ ->
        case input of
          Temporary inpath -> do
            alog DEBUG ("writeResult " <> show inpath)
            writeResult inpath
          Bytes bytes -> do
            withTempFile tmp "input.XXXXXXXXXX" $ \inpath inh -> do
              fromIO $ BS.hPutStr inh bytes >> hFlush inh >> hClose inh
              let cmd = proc "ls" ["-l", tmp]
              (_code, _out, _err) <- fromIO $ readCreateProcessWithExitCode cmd ""
              -- fromIO $ alog INFO (LL.showCreateProcessForUser cmd <> " -> " <> show out)
              alog DEBUG ("writeResult " <> show inpath)
              writeResult inpath
  where
    writeResult :: FilePath -> ExceptT (OneOf e) IO (Maybe InputOutput)
    writeResult inpath = do
      outpath <- fromIO $ emptyTempFile tmp ("output.XXXXXXXXXX" <> unpack (fileExtension typ))
      let cmd = vips_resize sc inpath outpath
      alog INFO (LL.showCreateProcessForUser cmd)
      (code, out, err) <- fromIO $ readCreateProcessWithExitCode cmd ""
      alog DEBUG ("code=" <> show code)
      alog DEBUG ("out=" <> show out)
      alog DEBUG ("err=" <> show err)
      case code of
        ExitFailure _n -> throwMember @_ @e $ CommandFailure [StartedFrom "scaleImage'",
                                                             CommandCreateProcess cmd,
                                                             CommandExitCode code]
        ExitSuccess -> do
          -- outbytes <- BS.readFile outpath
          pure $ Just $ Temporary outpath

-- | Trim an image's blank margins ('AutoTrim'): @vips find_trim@
-- finds the box the content is in, and @vips crop@ cuts it out.  vips
-- keeps the file type, so a transparent PNG stays transparent.  Its
-- @threshold@ is how far from the background a pixel must be to count
-- as content; at 30 the dust and the faint marks on a scanned
-- signature do not.  Transparent pixels count as background.  Nothing
-- if there is no margin, or no content.
trimImage' ::
  forall e.
  (Member FileError e, ConvertError SomeException (Either SomeException (OneOf e)), HasCallStack)
  => FilePath
  -> InputOutput
  -> FileType
  -> ExceptT (OneOf e) IO (Maybe InputOutput)
trimImage' _ _ PDF = throwMember @_ @e $ CannotCrop PDF
trimImage' _ _ CSV = throwMember @_ @e $ CannotCrop CSV
trimImage' _ _ Unknown = throwMember @_ @e $ CannotCrop Unknown
trimImage' tmp input typ = do
  fromIO $ createDirectoryIfMissing True tmp
  case input of
    Temporary inpath -> trim inpath
    Bytes bytes ->
      withTempFile tmp "input.XXXXXXXXXX" $ \inpath inh -> do
        fromIO $ BS.hPutStr inh bytes >> hFlush inh >> hClose inh
        trim inpath
  where
    trim :: FilePath -> ExceptT (OneOf e) IO (Maybe InputOutput)
    trim inpath = do
      box <- run (proc "vips" ["find_trim", inpath, "--threshold", "30"])
      header <- (<>) <$> run (proc "vipsheader" ["-f", "width", inpath]) <*> run (proc "vipsheader" ["-f", "height", inpath])
      case (traverse readMaybe (words box), traverse readMaybe (words header)) of
        (Just [l, t, w, h], Just [iw, ih :: Int])
          | w > (0 :: Int) && h > 0 && (l, t, w, h) /= (0, 0, iw, ih) -> do
              outpath <- fromIO $ emptyTempFile tmp ("output.XXXXXXXXXX" <> unpack (fileExtension typ))
              -- keep=icc for the reason 'vips_resize' gives.
              _ <- run (proc "vips" ["crop", inpath, outpath <> "[keep=icc]", show l, show t, show w, show h])
              pure $ Just $ Temporary outpath
        (Just [_, _, _, _], Just [_, _]) -> pure Nothing
        _ -> throwMember @_ @e (fromString ("trimImage' - unexpected vips output: " <> show (box, header)) :: FileError)
    run :: CreateProcess -> ExceptT (OneOf e) IO String
    run cmd = do
      alog DEBUG (LL.showCreateProcessForUser cmd)
      (code, out, _err) <- fromIO $ readCreateProcessWithExitCode cmd ""
      case code of
        ExitFailure _ -> throwMember @_ @e $ CommandFailure [StartedFrom "trimImage'",
                                                             CommandCreateProcess cmd,
                                                             CommandExitCode code]
        ExitSuccess -> pure (unpack (toStrict (decodeUtf8 out)))

-- | Version of 'withTempFile' that doesn't delete the temporary.
_withTempFile :: (MonadIO m{-, MonadMask m-}) => FilePath -> String -> (FilePath -> Handle -> m a) -> m a
_withTempFile path content f = liftIO (openTempFile path content) >>= \(path', handle) -> f path' handle

editImage' ::
    forall e m. (MonadIO m, MonadCatch m, Member FileError e, Member IOException e, MonadError (OneOf e) m, ConvertError SomeException (Either SomeException (OneOf e)), HasCallStack)
    => ImageCrop -> InputOutput -> FileType -> ImageShape -> m (Maybe InputOutput)
editImage' crop _ _ _ | crop == def = return Nothing
editImage' crop input typ ImageShape{_imageShapeRect = Right rect} =
  logIOError' $
    case commands of
      [] -> return Nothing
      _ -> Just <$> pipeline commands input
    where
      commands = buildPipeline typ [cut rect crop, rotate crop] (latexImageFileType typ)
      -- We can only embed JPEG and PNG images in a LaTeX
      -- includegraphics command, so here we choose which one to use.
      latexImageFileType GIF = JPEG
      latexImageFileType HEIC = JPEG
      latexImageFileType PPM = JPEG
      latexImageFileType JPEG = JPEG
      latexImageFileType PNG = JPEG
      latexImageFileType PDF = error "editImage' - Unexpected file type"
      latexImageFileType CSV = error "editImage' - Unexpected file type"
      latexImageFileType TIFF = JPEG
      latexImageFileType Unknown = error "editImage' - Unexpected file type"
editImage' _ _ typ _ = throwMember $ CannotCrop typ

data FileOperation =
  FileOperation
  { startType :: FileType
  , operation :: InputOutput -> CreateProcess
  , endType :: FileType
  }

cut :: ImageRect -> ImageCrop -> Maybe FileOperation
-- 'AutoTrim' is not done here, see 'trimImage''.
cut _ AutoTrim = Nothing
cut rect crop =
  case (leftCrop crop, rightCrop crop, topCrop crop, bottomCrop crop) of
    (0, 0, 0, 0) -> Nothing
    (l, r, t, b) -> Just (FileOperation
                          { startType = PPM
                          , operation =
                              pathOrStdin "pamcut"
                                ["-left", show l,
                                 "-right", show (_imageRectWidth rect - r - 1),
                                 "-top", show t,
                                 "-bottom", show (_imageRectHeight rect - b - 1)]
                          , endType = PPM })

rotate :: ImageCrop -> Maybe FileOperation
rotate AutoTrim = Nothing
rotate crop =
  case rotation crop of
    ThreeHr -> Just (FileOperation {startType = JPEG, operation = pathOrStdin "jpegtran" ["-rotate", "90"], endType = JPEG})
    SixHr -> Just (FileOperation {startType = JPEG, operation = pathOrStdin "jpegtran" ["-rotate", "180"], endType = JPEG})
    NineHr -> Just (FileOperation {startType = JPEG, operation = pathOrStdin "jpegtran" ["-rotate", "270"], endType = JPEG})
    ZeroHr -> Nothing

-- | A "typed" pipeline of file operations, the input of each
-- operation must match the output type of the previous one.  The
-- result is a series of operations that can be executed by the
-- pipeline function.
buildPipeline ::
     FileType -- ^ Pipeline start type
  -> [Maybe FileOperation]
  -> FileType -- ^ Pipeline result type
  -> [InputOutput -> CreateProcess]
buildPipeline start [] end = convert start end
buildPipeline start (Nothing : ops) end = buildPipeline start ops end
buildPipeline start (Just op@(FileOperation a cmd b) : ops) end
  | start /= a =
      convert start a ++ buildPipeline a (Just op : ops) end
  | otherwise =
      cmd : buildPipeline b ops end

-- | Return a pipeline that converts one file type to another
convert :: FileType -> FileType -> [InputOutput -> CreateProcess]
convert JPEG PPM = [pathOrStdin "jpegtopnm" []]
convert GIF PPM = [pathOrStdin "giftopnm" []]
-- Transparent pixels become white, as they look on the page.  Without
-- -mix pngtopnm keeps whatever colour they hold, often black.
convert PNG PPM = [pathOrStdin "pngtopnm" ["-mix", "-background", "white"]]
convert PPM JPEG = [pathOrStdin "cjpeg" []]
convert PPM GIF = [pathOrStdin "ppmtogif" []]
convert PPM PNG = [pathOrStdin "pnmtopng" []]
convert PNG x = convert PNG PPM ++ convert PPM x
convert GIF x = pathOrStdin "giftopnm" [] : convert PPM x
convert a b | a == b = []
convert a b = error $ "Unknown conversion: " ++ show a ++ " -> " ++ show b

pathOrStdin :: String -> [String] -> InputOutput -> CreateProcess
pathOrStdin cmd args (Bytes _) = proc cmd args
pathOrStdin cmd args (Temporary path) = proc cmd (args <> [path])

pipeline ::
  forall e m. (MonadIO m, MonadCatch m, Member FileError e, Member IOException e, MonadError (OneOf e) m, ConvertError SomeException (Either SomeException (OneOf e)), HasCallStack)
  => [InputOutput -> CreateProcess]
  -> InputOutput
  -> m InputOutput
pipeline [] input = return input
pipeline (p : ps) input =
  case input of
    Bytes bytes -> fromIO (LL.readCreateProcessWithExitCode (p input) bytes) >>= doResult
    Temporary _path -> fromIO (LL.readCreateProcessWithExitCode (p input) "") >>= doResult
  where
    doResult :: (ExitCode, BS.ByteString, BS.ByteString) -> m InputOutput
    -- doResult (Left e) = alog ERROR (LL.showCreateProcessForUser p ++ " -> " ++ show e) >> throwError e
    doResult (ExitSuccess, out, _) = pipeline ps (Bytes out)
    doResult (code, _, err) =
      let message = (LL.showCreateProcessForUser (p input) ++ " -> " ++ show code ++ " (" ++ show err ++ ")") in
        alog ERROR message >>
        -- Not actually an IOExeption, this is a process error exit
        throwMember (fromString message :: FileError)

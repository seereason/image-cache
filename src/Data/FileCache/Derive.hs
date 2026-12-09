-- | Create derived images

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS -ddump-minimal-imports #-}

module Data.FileCache.Derive
  ( ImageStats(..)
  , imageStatsDefault
  , imageStatsError
#if !__GHCJS__ && !(defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
  , testImageKeys
  , foregroundOrBackground

  , getImageFile
  , getImageFiles
  , getImageFileBackground
{-
  , getImageShape
  , getImageShapes
-}
  , queueImageTasks
#endif
  ) where

import Control.Lens.Path ( Value(..) )
import Data.SafeCopy (SafeCopy(version, kind), extension, Migrate(MigrateFrom, migrate), safeGet, safePut)
import Data.Serialize ( Serialize(..) )
import GHC.Generics ( Generic )
import GHC.Stack (CallStack, callStack, emptyCallStack, HasCallStack)
import Text.PrettyPrint.HughesPJClass ( Pretty(pPrint), text )

#if !__GHCJS__ && !(defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
import Control.Exception (fromException, IOException, SomeException)
import Control.Lens ( Field1(_1), has, _Left, _Right, over )
import Control.Monad (foldM, msum, unless, when)
import Control.Monad.Except ({-ExceptT,-} liftEither, runExceptT)
import Control.Monad.Reader (ask{-, ReaderT, runReaderT-})
import qualified Data.ByteString.Lazy as BS ( ByteString, length, readFile )
import Data.ByteString.UTF8 as UTF8 ()
import Data.FileCache.MD5 ( md5Hex )
import Data.FileCache.Background ( HasTasks, queueTasks )
import Data.FileCache.CacheMap ( ImageCached(ImageCached) )
import Data.FileCache.File ( File(File, _fileExt, _fileMessages, _fileChksum, _fileSource), FileSource(Derived, ThePath), HasFileExtension(..) )
import Data.FileCache.FileCache ( cacheLook, cachePut, cachePut_, fileCachePath, fileCachePathIO, HasFilePath, writeCacheFile )
import Data.FileCache.FileCacheTop ( FileCacheTop(FileCacheTop), fileCacheTop )
import Data.FileCache.FileError
  ( FileError(NoShapeFromKey, NoShapeOld, DamagedOriginalFile, MissingOriginalFile, MissingDerivedEntry,
              CacheDamageMigrated, MissingOriginalEntry, UnexpectedException, IOException), CacheFlag(RetryErrors) )
import Data.FileCache.ImageCrop ( ImageCrop(AutoTrim) )
import Data.FileCache.ImageFile ( ImageFile(..), ImageReady(ImageReady, _imageFile, _imageShape) )
import Data.FileCache.ImageIO ( editImage', InputOutput(Bytes, Temporary), MakeByteString(makeByteString), scaleImage', trimImage', uprightImage' )
import Data.FileCache.ImageKey
  ( ImageKey(..), ImagePath(ImagePath), originalKey, shapeFromKey,
    HasFileType(imageType), FileType, imageShape, HasImageShapeM(imageShapeM),
    ImageShape(_imageShapeType) )
import Data.FileCache.ImageRect (HasImageRect(imageRect), ImageRect(_imageRectWidth, _imageRectHeight), scaleFromDPI)
import Data.FileCache.Monads ( MonadFileCache, MonadFileCacheWriter )
import Data.FileCache.Rational (fromRat)
import Data.FileCache.Upload ( cacheOriginalFile )
import qualified Data.Foldable as Foldable (length)
import Data.Generics.Sum ( _Ctor )
-- import qualified Data.ListLike as ListLike ( ListLike(length) )
import Data.Map.Strict as Map ( filter, keysSet, Map, size, toList, union )
import Data.Map.Strict as Map (fromSet, insert)
import Data.Maybe (mapMaybe)
import Data.Set as Set ( member, Set, toList )
import Data.Text as T ( Text, pack )
-- import GHC.Stack (callStack, HasCallStack)
import Prelude hiding (length)
import SeeReason.Errors ( ConvertError(convertError), fromIO, Member, OneOf, put1, throwMember, tryMember )
import SeeReason.Log ( alog, alogDrop )
import System.Directory ( createDirectoryIfMissing, doesFileExist, renameFile )
import System.FilePath ((</>), takeDirectory)
import System.Log.Logger ( Priority(..) )
import System.Posix.Files (createLink, removeLink)
import Text.PrettyPrint.HughesPJClass (prettyShow)
#endif

-- * ImageStats

-- Statistics about the server status of the images in this reports.
data ImageStats
  = ImageStats
    { _keys :: Int
    , _ready :: Int
    , _shapes :: Int
    , _errors :: [String]
    , _stack :: CallStack
    } deriving (Generic, Eq, Ord, Show)

instance Value ImageStats where hops _ = []
instance SafeCopy ImageStats where version = 1; kind = extension
instance Serialize ImageStats where get = safeGet; put = safePut
instance Pretty ImageStats where pPrint = text . show

instance Migrate ImageStats where
  type MigrateFrom ImageStats = ImageStats_0
  migrate (ImageStats_0 a b c _) =  ImageStats a b c [] emptyCallStack

data ImageStats_0
  = ImageStats_0
    { _keys_0 :: Int
    , _ready_0 :: Int
    , _shapes_0 :: Int
    , _errors_0 :: Int
    } deriving (Generic, Eq, Ord, Show)

instance SafeCopy ImageStats_0
instance Serialize ImageStats_0 where get = safeGet; put = safePut

imageStatsDefault = ImageStats 0 0 0 [] emptyCallStack

-- | This is thrown if we get some timeout not releated to image
-- generation - i.e. generating the latex or pdf file took too long.
imageStatsError :: (Show e, HasCallStack) => e -> ImageStats
imageStatsError e = ImageStats 0 0 0 [show e] callStack

#if !__GHCJS__ && !(defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
-- | Throw an exception if there are more than 20 unavailable
-- images.  This sends the images to the background image
-- generator thread, aborts whatever we are doing, and puts up a
-- "come back later" message.
testImageKeys ::
  forall a e m. (MonadFileCache a e m, HasCallStack)
  => Set ImageKey
  -> m (Map ImageKey (Either FileError ImageFile), ImageStats)
testImageKeys ks = do
  shapes :: Map ImageKey (Either FileError ImageFile)
    <- getImageShapes mempty ks
  let ready = Map.filter (has (_Right . _Ctor @"ImageFileReady")) shapes
      -- Files that have been requested but not yet written out
      unready = Map.filter (has (_Right . _Ctor @"ImageFileShape")) shapes
      -- Files that were written out but have gone missing, or were
      -- recorded with the retired NoShapeOld error constructor.
      missing = Map.filter (\e -> has (_Left . _Ctor @"MissingDerivedEntry") e ||
                                  has (_Left . _Ctor @"NoShapeOld") e) shapes
      -- needed = Map.keysSet unready <> Map.keysSet missing
  let stats = ImageStats {_keys = Map.size shapes,
                          _ready = Map.size ready,
                          _shapes = Map.size unready,
                          _errors = fmap show (Map.toList missing),
                          _stack = callStack }
  alog DEBUG ("#keys=" <> show (_keys stats))
  alog DEBUG ("#ready=" <> show (_ready stats))
  alog DEBUG ("#unready image shapes: " <> show (_shapes stats))
  alogDrop id DEBUG ("#errors=" <> show (_errors stats))
  pure (Map.union unready missing, stats)

-- | Decide whether there are enough images to be built that we
-- need to do them in the background
foregroundOrBackground ::
  forall a e m.
  (MonadFileCacheWriter a e m,
   -- HasTasks key a (OneOf e) m,
   Member ImageStats e,
   HasCallStack)
  => ([ImageKey] -> m ())
  -> Set ImageKey
  -> m ()
foregroundOrBackground enq ks = do
  alogDrop id INFO ("#ks=" <> show (Foldable.length ks))
  (needed, stats) <- over _1 Map.keysSet <$> testImageKeys ks
  -- let needed = Map.keysSet mp
  case _shapes stats + Foldable.length (_errors stats) > 20 of
    True -> do
      alog DEBUG ("needed=" <> show needed)
      enq (Set.toList needed)
      throwMember stats
    False -> do
      _ <- getImageFiles mempty needed
      alog DEBUG ("getImageFiles " <> show needed)
      pure ()
#if 0
  view (to (taskQueue @key)) >>= \case
    -- Number of errors does not seem to be a useful heuristic - can
    -- these errors be corrected by waiting?
    _ | _shapes stats + Foldable.length (_errors stats) > 20 -> do
      alog DEBUG ("needed=" <> show needed)
      enq (Set.toList needed)
      throwMember stats
    _ -> do
      _ <- getImageFiles mempty needed
      alog DEBUG ("getImageFiles " <> show needed)
      pure ()
#endif

getImageShape ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => Set CacheFlag
  -> ImageKey
  -> m (Either FileError ImageFile)
getImageShape flags key = do
  cacheLook key >>= cacheImageShape flags key

getImageFile ::
  forall r e m. (MonadFileCacheWriter r e m, HasCallStack)
  => Set CacheFlag
  -> ImageKey
  -> m (Either FileError ImageFile)
getImageFile flags key = do
  getImageShape flags key >>= \case
    Left e -> pure $ Left e
    Right (ImageFileShape _) -> cacheImageFile key
    Right i@(ImageFileReady _) -> pure $ Right i

-- No MonadFileCacheWriter constraint.
getImageFileBackground ::
  forall r e m task. (MonadFileCache r e m, HasTasks task r (OneOf e) m, HasCallStack)
  => (ImageKey -> task)
  -> Set CacheFlag
  -> ImageKey
  -> m (Either FileError ImageFile)
getImageFileBackground task flags key = do
  getImageShape flags key >>= \case
    Left e -> do
      -- alog DEBUG ("e=" <> show e)
      pure $ Left e
    Right i@(ImageFileShape _shape) -> do
      -- alog DEBUG ("shape=" <> show shape)
      queueImageTasks task [] [key]
      pure $ Right i
    Right i@(ImageFileReady _ready) -> do
      -- alog DEBUG ("ready=" <> show ready)
      pure $ Right i

getImageFiles ::
  forall r e m. (MonadFileCacheWriter r e m, HasCallStack)
  => Set CacheFlag
  -> Set ImageKey
  -> m (Map ImageKey (Either FileError ImageFile))
getImageFiles flags keys =
  foldM (\r key -> getImageFile flags key >>= \v -> pure (Map.insert key v r))
        (mempty :: Map ImageKey (Either FileError ImageFile)) keys

getImageShapes ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => Set CacheFlag
  -> Set ImageKey
  -> m (Map ImageKey (Either FileError ImageFile))
getImageShapes flags keys =
  sequence $ Map.fromSet (getImageShape flags) keys
  -- sequence $ Map.fromSet (getImageShape flags) keys

-- | Compute the shapes of a requested image
cacheImageShape ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => Set CacheFlag
  -> ImageKey
  -> Maybe (Either FileError ImageFile)
  -> m (Either FileError ImageFile)
cacheImageShape _ key Nothing = do
  -- alog DEBUG ("key=" ++ prettyShow key ++ " (miss)")
  -- A placeholder used to be written here first, an error to be
  -- replaced by the shape a moment later.  Every write waits for the
  -- disk, and a document with hundreds of new images made two of them
  -- for each before it could answer.  If working out the shape fails
  -- with a FileError that is what gets written; if it throws anything
  -- else nothing is, and the next lookup starts here again, which is
  -- what the placeholder amounted to ('retryAlways').
  buildAndCache
    where
      buildAndCache :: m (Either FileError ImageFile)
      buildAndCache =
        tryMember @FileError (buildImageShape key) >>= cachePut key . over _Right ImageFileShape
cacheImageShape _ _ (Just (Right (ImageFileShape shape))) = do
  -- alog DEBUG ("key=" ++ prettyShow key ++ " (shape)")
  -- This value shouldn't be here in normal operation
  return (Right (ImageFileShape shape))
cacheImageShape flags key (Just (Right (ImageFileReady img@ImageReady{..}))) = do
  -- Final validation - does the file we are supposed to have
  -- created in the previous case actually exist?
  path <- fileCachePath (ImagePath key)
  fromIO (doesFileExist path) >>= \case
    False -> do
      alog INFO ("missing cache file: " <> prettyShow key <> " -> " <> show path)
      -- Return the shape so the system can regenerate this file
      -- pure $ Left $ MissingDerivedEntry key
      pure $ Right $ ImageFileShape _imageShape
    True ->
      enlarged key _imageShape >>= \case
        True -> do
          alog NOTICE ("rebuilding enlarged image: " <> prettyShow key)
          cacheImageShape flags key Nothing
        False -> do
          -- alog DEBUG ("cacheImageShape key=" ++ prettyShow key ++ " (hit)")
          pure $ Right $ ImageFileReady img
cacheImageShape flags key (Just (Left e))
  | Set.member RetryErrors flags || retryAlways e = do
      -- alog DEBUG ("key=" ++ prettyShow key ++ " (retry)")
      -- Looking the image up again usually gets the same answer, and
      -- there is no need to log that to the acid state every time.
      result <- tryMember @FileError (buildImageShape key)
      if result == Left e
        then pure (Left e)
        else cachePut key (over _Right ImageFileShape result)
  | otherwise =
      -- The error stays until someone asks with RetryErrors.  Trying
      -- again on every lookup meant a report with one image that could
      -- not be built queued and rebuilt it on each request, and never
      -- got its PDF.
      pure (Left e)

-- | Errors that are tried again whatever the flags say.  Some mean
-- the shape was never computed.  The others are the original's
-- error, which looking up the original again finds cheaply, and
-- which has to go away when the original is uploaded again.
retryAlways :: FileError -> Bool
retryAlways (NoShapeFromKey _) = True
retryAlways (NoShapeOld _) = True
retryAlways CacheDamageMigrated = True
retryAlways (MissingOriginalEntry _) = True
retryAlways (MissingOriginalFile _ _) = True
retryAlways (DamagedOriginalFile _ _) = True
-- An IOException from a build is the moment's -- a file busy, a disk
-- full -- not the image's, so it is not kept: it was the "resource
-- busy" of two builds at once that, kept, broke an image for good.
retryAlways (IOException _) = True
retryAlways _ = False

-- | Was this image built with more pixels than its key now calls for?
-- Until 'scaleFromDPI' was capped at 1, a small original asked for at
-- a large size and high DPI was scaled up -- a 574x538 PNG came out
-- 2400x2250.  Looking such an image up rebuilds it, so the cache
-- repairs itself one image at a time as they are used.  The pixel
-- count is compared rather than the sides, which a rotation swaps.
enlarged ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => ImageKey
  -> ImageShape
  -> m Bool
enlarged (ImageOriginal _ _) _ = pure False
enlarged key stored =
  tryMember @FileError (buildImageShape key) >>= \case
    Left _ -> pure False
    Right expected ->
      pure $ case (area <$> imageRect stored, area <$> imageRect expected) of
        (Right s, Right e) -> s * 100 > e * 101
        _ -> False
  where
    area :: ImageRect -> Integer
    area r = toInteger (_imageRectWidth r) * toInteger (_imageRectHeight r)
    _ = callStack

-- | These are meant to be inexpensive operations that determine the
-- shape of the desired image, with the actual work of building them
-- deferred and forked into the background.  Are they actually
-- inexpensive?  We read the original bytestring and call file(1) to
-- get the shape and orientation of that image, and the other
-- operations are pure.
buildImageShape ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => ImageKey
  -> m ImageShape
buildImageShape key0 = do
  -- alog DEBUG ("key0=" <> show key0)
  shape <- originalShape key0
  -- alog DEBUG ("shape=" <> show shape)
  pure $ shapeFromKey shape key0
  where
    originalShape key@(ImageOriginal csum typ) =
      cacheLook (originalKey key) >>=
      maybe
        (do alog ALERT ("Missing original: " <> show (originalKey key))
            path <- fileCachePath (csum, typ)
            (_key, file) <- cacheOriginalFile (Just (ThePath path)) path
            alog ALERT ("Missing original found: " <> show path)
            pure $ fileShape file)
        (either throwMember (pure . fileShape))
    originalShape key = originalShape (originalKey key)
    fileShape (ImageFileReady img) = _imageShape img
    fileShape (ImageFileShape s) = s

{-
buildImage ::
  (MonadFileCacheWriter r e m, HasCallStack)
  => ImageKey
  -> ImageFile
  -> m (Either FileError ImageFile)
buildImage key (ImageFileShape _shape) = cacheImageFile key
buildImage _ i@(ImageFileReady _) = pure (Right i)
-}

-- | Look up the key in the cache, if a miss call 'buildImageFile' and
-- cache the result.
cacheImageFile ::
  (MonadFileCacheWriter r e m, {-ConvertError SomeException (Either SomeException (OneOf e)),-} HasCallStack)
  => ImageKey
  -> m (Either FileError ImageFile)
cacheImageFile key = do
  -- Check the cache one last time - this image might appear more than once in this request
  cacheLook key >>=
    maybe (pure (Left (UnexpectedException "Impossible cache miss")))
          (either (pure . Left)
            (\case file@(ImageFileReady (ImageReady {..})) -> do
                     path <- fileCachePathIO key
                     -- It appears it was already built and cached.
                     -- But is it actually there?
                     fromIO (doesFileExist path) >>= \case
                       True -> pure (Right file) -- smooth sailing
                       False -> do
                         -- Cache file is missing, rebuild it
                         _ <- tryBuild (buildImageFile key _imageShape) >>= cachePut key
                         -- did that work?
                         fromIO (doesFileExist path) >>= \case
                           True -> alog NOTICE ("Missing image cache file re-created: " <> show path)
                           -- It did not - very bad situation, this will happen every time.
                           False -> alog EMERGENCY ("Unable to re-create missing image cache file: " <> show path)
                         pure (Right file)
                   (ImageFileShape shape') -> do
                     -- Proceed with the build
                     tryBuild (buildImageFile key shape') >>= cachePut key))

-- | Run a build, returning an 'IOException' as well as a 'FileError'
-- so that either is recorded in the cache.  A failure that is not
-- recorded leaves the bare shape there, and the build is tried again
-- on every request.
tryBuild ::
  forall r e m a. (MonadFileCache r e m, HasCallStack)
  => m a -> m (Either FileError a)
tryBuild build =
  either (Left . IOException) id <$> tryMember @IOException (tryMember @FileError build)

type E = '[FileError, IOException]

instance ConvertError SomeException (Either SomeException (OneOf E)) where
  convertError e =
    maybe (Left e) Right $
      msum @[] [fmap put1 (fromException e :: Maybe FileError),
                fmap put1 (fromException e :: Maybe IOException)]

#if 0
-- | This is used to implement the image portion of doTask for
-- whatever the ultimate 'DoTask' sum type is.
cacheImageFileIO ::
  (MonadFileCacheWriter a E (ReaderT a (ExceptT (OneOf E) IO)), HasCallStack)
  => a -> ImageKey -> IO ()
cacheImageFileIO a key =
  runExceptT @(OneOf E) (runReaderT (cacheImageFile key) a) >>= \case
    Left e -> alog ERROR ("error building " <> show key <> ": " ++ show e)
    Right (Left e) -> alog ERROR ("error building " <> show key <> ": " ++ show e)
    Right (Right _file) -> alog INFO ("completed " <> show key)
#endif

-- | Given an 'ImageKey' and 'ImageShape', build the corresponding
-- 'ImageFile' and write the image file.  This can be used to repair
-- missing cache files.
buildImageFile ::
  forall r e m. (MonadFileCacheWriter r e m, {-ConvertError SomeException (Either SomeException (OneOf e)),-} HasCallStack)
  => ImageKey -> ImageShape -> m ImageFile
buildImageFile key shape = do
  alog DEBUG ("key=" <> show key)
  (key', result) <- buildImageBytes Nothing key
  bs <- makeByteString result
  -- key' may differ from key due to removal of no-ops.  If so we hard
  -- link the corresponsing image files so both keys work.
  let file = File { _fileSource = Derived
                  , _fileChksum = md5Hex bs
                  , _fileMessages = []
                  , _fileExt = fileExtension (_imageShapeType shape) }
  let img = ImageFileReady (ImageReady { _imageFile = file, _imageShape = shape })
  path <- fileCachePathIO (ImageCached key img) -- the rendered key
  fromIO (doesFileExist path) >>= \case
    False -> installCacheFile path result
    True -> repairDamagedCache path bs
  hardLinkCanonicalImage path key' img bs
  pure img

installCacheFile ::
  forall r e m. ({-MonadCatch m,-} MonadFileCacheWriter r e m, HasCallStack)
  => FilePath -> InputOutput -> m ()
installCacheFile path (Bytes bs) = fromIO $ do
  alog DEBUG ("Writing new cache file: " <> show path)
  writeCacheFile path bs
installCacheFile to (Temporary from) = fromIO $ do
  alog DEBUG ("Moving new cache file: " <> show from <> " -> " <> show to)
  createDirectoryIfMissing True (takeDirectory to)
  renameFile from to

repairDamagedCache ::
  forall r e m. (MonadFileCacheWriter r e m, HasCallStack)
  => FilePath -> BS.ByteString -> m ()
repairDamagedCache path bs = do
  -- The cached file exists.
  bs' <- fromIO $ BS.readFile path
  case bs == bs' of
    False -> do
      -- Do we have to worry that this file is in the process of
      -- being written?  This needs review.  Assuming it is
      -- damaged because the contents do not match.
      alog WARNING ("Replacing damaged cache file: " <> show path <>
                                   " length " <> show (BS.length bs') <>
                                   " -> " <> show (BS.length bs))
      fromIO $ writeCacheFile path bs
    True ->
      -- The image file already exists and contains what we
      -- expected.  Is this worth a warning?
      alog INFO ("Cache file for new key already exists: " <> show path)

hardLinkCanonicalImage ::
  forall r e m. (MonadFileCacheWriter r e m, HasCallStack)
  => FilePath -> ImageKey -> ImageFile -> BS.ByteString -> m ()
hardLinkCanonicalImage path key' img bs = do
  path' <- fileCachePathIO (ImageCached key' img) -- the equivalent file
  when (path /= path') $ do
    -- The key contained no-ops, so the returned key is different.
    -- Hard link the returned key to the image file.
    fromIO (doesFileExist path') >>= \case
      True -> do
        bs' <- fromIO $ BS.readFile path'
        unless (bs == bs') $ do
          fromIO (removeLink path')
          fromIO (createLink path path')
      False -> do
        fromIO (createLink path path')

-- | Retrieve the 'ByteString' associated with an 'ImageKey'.
buildImageBytes ::
  forall r e m. (MonadFileCache r e m, {-ConvertError SomeException (Either SomeException (OneOf e)),-} HasCallStack)
  => Maybe FileSource -- ^ Where the original comes from
  -> ImageKey -- ^ Description of the derived image
  -> m (ImageKey, InputOutput) -- ^ The revised ImageKey and the final image
buildImageBytes source key@(ImageOriginal csum typ) =
  cacheLook key >>=
  maybe ((key,) <$> buildImageBytesFromFile source key csum typ)
        (\img -> (key,) <$> either (rebuildImageBytes source key typ)
                                   (lookImageBytes . ImageCached key) img)
  where _ = callStack
buildImageBytes source key@(ImageUpright key') = do
  (key'', result) <- buildImageBytes source key'
  uprightImage' result >>= return . maybe (key'', result) (key,)
buildImageBytes source key@(ImageScaled sz dpi key') = do
  (key'', result) <- buildImageBytes source key'
  -- the buildImageBytes that just ran might have this info
  bs <- makeByteString result
  shape <- imageShapeM bs
  case either (const Nothing) (scaleFromDPI sz dpi) (imageRect shape) of
    Nothing -> return (key'', result)
    Just sc -> do
      FileCacheTop top <- fileCacheTop <$> ask
      let tmp = top </> "tmp"
      scaled :: Maybe InputOutput
        <- liftEither =<< fromIO (runExceptT (scaleImage' tmp (fromRat sc) result (imageType shape)))
      pure $ maybe (key'', result) (key,) scaled
buildImageBytes source key@(ImageCropped AutoTrim key') = do
  (key'', result) <- buildImageBytes source key'
  bs <- makeByteString result
  shape <- imageShapeM bs
  FileCacheTop top <- fileCacheTop <$> ask
  trimmed <- liftEither =<< fromIO (runExceptT (trimImage' (top </> "tmp") result (imageType shape)))
  pure $ maybe (key'', result) (key,) trimmed
buildImageBytes source key@(ImageCropped crop key') = do
  (key'', result) <- buildImageBytes source key'
  bs <- makeByteString result
  shape <- imageShapeM bs
  maybe (key'', result) (key,) <$> editImage' crop result (imageType shape) (imageShape shape)

-- | Look up the image FilePath and read the ByteString it contains.
lookImageBytes ::
  forall r e m a. (MonadFileCache r e m, HasFilePath a, HasCallStack)
  => a -> m InputOutput
lookImageBytes a = do
  path <- fileCachePath a
  Bytes <$> fromIO (BS.readFile path)
  where _ = callStack

#if 0
-- | Need to add the Installed constructor to the InputOutput type
lookImagePath ::
  forall r e m a. (MonadFileCache r e m, HasFilePath a, HasCallStack)
  => a -> m InputOutput
lookImagePath a = do
  Installed <$> fileCachePath a
  where _ = callStack
#endif

-- | There is an error stored in the cache, maybe it can be repaired
-- now?  Be careful not to get into a loop doing this.
rebuildImageBytes ::
  forall e r m. (MonadFileCache r e m, HasCallStack)
  => Maybe FileSource -> ImageKey -> FileType -> FileError -> m InputOutput
rebuildImageBytes source key _typ e | retry e = do
  alog ALERT ("Retrying build of " ++ show key ++ " (e=" ++ show e ++ ")")
  path <- fileCachePath (ImagePath key)
  bs <- fromIO (BS.readFile path)
  _cached <- cacheOriginalFile source bs
  return $ Bytes bs
    where
      retry (MissingOriginalEntry _) = True -- transient I think
      retry CacheDamageMigrated = True -- obsolete error type is obsolete
      retry (MissingDerivedEntry _) = False -- troubling if this happens
      retry _ = False
rebuildImageBytes _ key _typ e = do
  alog INFO ("Not retrying build of " ++ show key ++ " (e=" ++ show e ++ ")")
  throwMember e

-- There's a chance the file is just sitting on disk even though
-- it is not in the database - see if we can read it and verify
-- its checksum.
buildImageBytesFromFile ::
  forall r e m. (MonadFileCache r e m, HasCallStack)
  => Maybe FileSource -> ImageKey -> Text -> FileType -> m InputOutput
buildImageBytesFromFile source key csum _typ = do
  -- If we get a cache miss for an ImageOriginal key something
  -- has gone wrong.  Try to rebuild from the file if it exists.
  path <- fileCachePath (ImagePath key)
  exists <- fromIO (doesFileExist path)
  case exists of
    False -> do
      let e = MissingOriginalFile key path
      cachePut_ key (Left e :: Either FileError ImageFile)
      throwMember e
    True -> do
      bs <- makeByteString path
      let csum' = md5Hex bs
      case csum' == csum of
        False -> do
          let e = DamagedOriginalFile key path
          alog ERROR ("Checksum mismatch - " <> show e)
          cachePut_ key (Left e :: Either FileError ImageFile)
          throwMember e
        True -> do
          alog ALERT ("recaching " ++ show key)
          _cached <- cacheOriginalFile source bs
          return $ Bytes bs

-- | Enqueue 'ImageFile' builds for any of the 'ImageKey's that have a
-- 'ImageShape' but are not 'ImageReady'.
queueImageTasks ::
  forall a e m task. (MonadFileCache a e m, HasTasks task a (OneOf e) m, HasCallStack)
  => (ImageKey -> task)
  -> Set CacheFlag
  -> [ImageKey]
  -> m ()
queueImageTasks enq flags keys = do
  -- alog DEBUG ("keys=" <> show keys)
  -- Get the shape in the foreground, then build the final image files in the background.
  --
  -- Read each record rather than recomputing it.  Recomputing wrote a
  -- placeholder and then a bare shape over whatever was there, and a
  -- caller has just seen a bare shape, so if the worker finished the
  -- image in between, its ready record was overwritten and the image
  -- was built again on every request.
  images :: [Either FileError (ImageKey, ImageFile)]
    <- mapM (\key -> fmap (key,) <$> getImageShape flags key) keys
  let shapes :: [ImageKey]
      shapes = mapMaybe (\case Right (key, ImageFileShape _) -> Just key
                               Right (_, ImageFileReady _) -> Nothing -- no work to do
                               Left _ -> Nothing) images
  -- alog DEBUG ("shapes=" <> show shapes)
  let tasks = fmap enq shapes
  -- alog DEBUG ("tasks=" <> show tasks)
  queueTasks tasks

{-
-- | See if images are already in the cache
cacheLookImages ::
  (MonadFileCache r e m, HasCallStack)
  => Set ImageKey -> m (Map ImageKey (Maybe (Either FileError ImageFile)))
cacheLookImages keys = sequence $ fromSet cacheLook keys

foregroundBuilds ::
  (MonadFileCache r e m, HasCallStack)
  => [(ImageKey, Either FileError ImageFile)]
  -> m [(Either FileError ImageFile)]
foregroundBuilds pairs =
  mapM (uncurry doImage) pairs
  where
    doImage key (Right (ImageFileShape shape)) =
      cacheImageFile key shape
    doImage _ x = return x
-}
#endif

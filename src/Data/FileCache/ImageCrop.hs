{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoOverloadedLists #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Data.FileCache.ImageCrop
  ( -- * ImageCrop
    ImageCrop(..)
  , ImageCrop_1(..)
  , Rotation(..)
  ) where

import Control.Applicative ((<|>))
import Control.Lens.Path ( HOP(FIELDS), pathInstances, Value(..) )
import Control.Monad (ap)
import Data.Data ( Data )
import Data.Default ( Default(def) )
import Data.SafeCopy ( base, extension, Migrate(..), safeGet, safePut, SafeCopy(kind, version) )
import Data.Serialize ( Serialize(..) )
import Data.Text (pack)
import Data.Typeable (Typeable)
import GHC.Generics ( Generic )
import "th-lift" Language.Haskell.TH.Lift (Lift)
import Text.PrettyPrint.HughesPJClass ( Pretty(pPrint), text )

#if MIN_VERSION_template_haskell(2,17,0)
#else
import Web.Routes.TH ( derivePathInfo )
#endif

import Web.Routes (PathInfo(..), segment)

-- * ImageCrop

-- |This describes the cropping and rotation of an image.
data ImageCrop
    = ImageCrop
      { topCrop :: Int
      , bottomCrop :: Int
      , leftCrop :: Int
      , rightCrop :: Int
      , rotation :: Rotation
      }
    | AutoTrim
      -- ^ Trim the blank margins, as @vips find_trim@ finds them,
      -- keeping the image's file type and any transparency
      -- ('Data.FileCache.ImageIO.trimImage'').  How much that is is
      -- not known until it has run, so a key's predicted shape is the
      -- image's untrimmed ('Data.FileCache.ImageRect.cropImageRect').
      -- No rotation: crop with 'ImageCrop' as well for that.
    deriving (Generic, Eq, Ord, Data, Read, Show, Typeable)

instance Default ImageCrop where def = ImageCrop 0 0 0 0 ZeroHr
instance Serialize ImageCrop where get = safeGet; put = safePut
-- | 2026-12-02.  Added 'AutoTrim'.
instance SafeCopy ImageCrop where kind = extension; version = 2
instance Pretty ImageCrop where
    pPrint (ImageCrop 0 0 0 0 ZeroHr) = text "(no crop)"
    pPrint (ImageCrop t b l r ZeroHr) = text $ "(crop " <> show (b, l) <> " -> " <> show (t, r) <> ")"
    pPrint (ImageCrop t b l r rot) = text $ "(crop " <> show (b, l) <> " -> " <> show (t, r) <> ", rot " ++ show rot ++ ")"
    pPrint AutoTrim = text "(auto trim)"

instance Migrate ImageCrop where
  type MigrateFrom ImageCrop = ImageCrop_1
  migrate (ImageCrop_1 t b l r rot) = ImageCrop t b l r rot

-- | The type before 'AutoTrim', frozen so 'Migrate' can read what
-- version 1 wrote.
data ImageCrop_1
    = ImageCrop_1
      { topCrop_1 :: Int
      , bottomCrop_1 :: Int
      , leftCrop_1 :: Int
      , rightCrop_1 :: Int
      , rotation_1 :: Rotation
      } deriving (Generic, Eq, Ord, Data, Read, Show, Typeable)

instance Serialize ImageCrop_1 where get = safeGet; put = safePut
instance SafeCopy ImageCrop_1 where kind = base; version = 1

-- * Rotation

data Rotation = ZeroHr | ThreeHr | SixHr | NineHr
  deriving (Generic, Eq, Ord, Show, Read, Data, Typeable, Lift)

instance Default Rotation where def = ZeroHr
instance SafeCopy Rotation where version = 0
instance Serialize Rotation where get = safeGet; put = safePut
instance Value Rotation where hops _ = []

#if MIN_VERSION_template_haskell(2,17,0)
instance PathInfo ImageCrop where
      toPathSegments inp_aAxw
        = case inp_aAxw of {
            ImageCrop arg_aAxx arg_aAxy arg_aAxz arg_aAxA arg_aAxB
              -> ((++) [pack "image-crop"])
                   (((++) (toPathSegments arg_aAxx))
                      (((++) (toPathSegments arg_aAxy))
                         (((++) (toPathSegments arg_aAxz))
                            (((++) (toPathSegments arg_aAxA)) (toPathSegments arg_aAxB)))));
            AutoTrim -> [pack "auto-trim"] }
      fromPathSegments
        = (ap
             ((ap
                 ((ap
                     ((ap
                         ((ap
                             (segment (pack "image-crop")
                                >> return ImageCrop))
                            fromPathSegments))
                        fromPathSegments))
                    fromPathSegments))
                fromPathSegments))
            fromPathSegments
          <|> (segment (pack "auto-trim") >> return AutoTrim)
instance PathInfo Rotation where
      toPathSegments inp_aAyb
        = case inp_aAyb of
            ZeroHr -> [pack "zero-hr"]
            ThreeHr -> [pack "three-hr"]
            SixHr -> [pack "six-hr"]
            NineHr -> [pack "nine-hr"]
      fromPathSegments
        = ((<|>)
             (((<|>)
                 (((<|>)
                     (segment (pack "zero-hr")
                        >> return ZeroHr))
                    (segment (pack "three-hr")
                       >> return ThreeHr)))
                (segment (pack "six-hr")
                   >> return SixHr)))
            (segment (pack "nine-hr")
               >> return NineHr)
#else
$(concat <$>
  sequence
  [ derivePathInfo ''ImageCrop
  , derivePathInfo ''Rotation
  ])
#endif

$(pathInstances [FIELDS] =<< [t|ImageCrop|])

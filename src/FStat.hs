{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE UnicodeSyntax     #-}
{-# LANGUAGE ViewPatterns      #-}

{-| FStat data type, with accessors & uti/utility functions -}

-- we export the c'tor for FStat so that clients can make their own for
-- mock purposes
module FStat
  ( FileType(..), FStat( FStat )
  , access, dev_id, dev_major, dev_minor, ftype, group, inode, mkfstat, nlinks
  , owner, perms, sampleLStat0, size, specialDeviceID, status_change
  , permsUser, permsGroup, permsOther
  , ftypeLSTxt, permLSTxt
  )
where

import Prelude  ( div, error, fromIntegral, rem )

-- base --------------------------------

import Data.Bits           ( (.&.), (.>>.) )
import Data.Bool           ( Bool( False,True ) )
import Data.Eq             ( Eq )
import Data.Function       ( ($) )
import Data.Monoid         ( mconcat )
import Data.Word           ( Word8, Word16, Word64 )
import System.Posix.Types  ( CUid, CGid, DeviceID, FileID
                           , FileMode, GroupID, LinkCount, UserID )
import Text.Show           ( Show )

-- base-unicode-symbols ----------------

import Data.Function.Unicode  ( (∘) )
import Prelude.Unicode        ( (≡) )

-- data-textual ------------------------

import Data.Textual  ( Printable( print ) )

-- text --------------------------------

import Data.Text  qualified as  T

-- text-printer ------------------------

import qualified  Text.Printer  as  P

-- tfmt --------------------------------

import Text.Fmt  ( fmt )

-- time --------------------------------

import Data.Time.Clock        ( UTCTime )
import Data.Time.Clock.POSIX  ( POSIXTime, posixSecondsToUTCTime )

-- unix --------------------------------

import System.Posix.Files  ( FileStatus
                           , accessTimeHiRes, deviceID, fileGroup, fileID
                           , fileMode, fileOwner, fileSize, fileTypeModes
                           , intersectFileModes, isBlockDevice
                           , isCharacterDevice, isDirectory, isNamedPipe
                           , isRegularFile, isSocket, isSymbolicLink, linkCount
                           , modificationTimeHiRes, specialDeviceID
                           , statusChangeTimeHiRes
                           )

--------------------------------------------------------------------------------

{-| enumeration of file types -}

data FileType = BlockDevice | CharacterDevice | NamedPipe | RegularFile
              | Directory   | SymbolicLink    | Socket
  deriving (Eq,Show)

----------------------------------------

{-| file type of a stat result -}
fileType ∷ FileStatus → FileType
fileType (isBlockDevice     → True) = BlockDevice
fileType (isCharacterDevice → True) = CharacterDevice
fileType (isNamedPipe       → True) = NamedPipe
fileType (isRegularFile     → True) = RegularFile
fileType (isDirectory       → True) = Directory
fileType (isSymbolicLink    → True) = SymbolicLink
fileType (isSocket          → True) = Socket
fileType s = error $ [fmt|unknown file type: %w|]
                       (fileMode s `intersectFileModes` fileTypeModes)

------------------------------------------------------------

{-| stat result as a record -}
data FStat = FStat { _ftype          ∷ FileType
                   , _dev_id         ∷ DeviceID
                   , _special_dev_id ∷ DeviceID
                   , _inode          ∷ FileID
                   , _fmode          ∷ FileMode
                   , _nlinks         ∷ LinkCount
                   , _owner          ∷ UserID
                   , _group          ∷ GroupID
                   , _size           ∷ Word64
                   , _access         ∷ POSIXTime
                   , _modification   ∷ POSIXTime
                   , _status_change  ∷ POSIXTime
                   }
  deriving (Eq,Show)

----------------------------------------

{-| fstat device ID -}
dev_id ∷ FStat → DeviceID
dev_id = _dev_id

----------------------------------------

{-| fstat file type -}
ftype ∷ FStat → FileType
ftype = _ftype

----------------------------------------

{-| fstat inode -}
inode ∷ FStat → FileID
inode = _inode

----------------------------------------

{-| fstat number of links -}
nlinks ∷ FStat → LinkCount
nlinks = _nlinks

----------------------------------------

{-| fstat special device ID -}
special_dev_id ∷ FStat → DeviceID
special_dev_id = _special_dev_id

----------------------------------------

{-| fstat device major number -}
dev_major ∷ FStat → Word8
dev_major s = fromIntegral $ special_dev_id s `div` 256

----------------------------------------

{-| fstat device minor number -}
dev_minor ∷ FStat → Word8
dev_minor s = fromIntegral $ special_dev_id s `rem` 256

----------------------------------------

{-| fstat file size -}
size ∷ FStat → Word64
size = _size

----------------------------------------

{-| fstat file permissions -}
perms ∷ FStat → Word16
perms s = fromIntegral $ _fmode s .&. 0o7777

----------------------------------------

{-| fstat file owner -}
owner ∷ FStat → CUid
owner = _owner

----------------------------------------

{-| fstat file group -}
group ∷ FStat → CGid
group = _group

----------------------------------------

{-| fstat file last access time -}
access ∷ FStat → UTCTime
access = posixSecondsToUTCTime ∘ _access

----------------------------------------

{-| fstat file last modification time -}
modification ∷ FStat → UTCTime
modification = posixSecondsToUTCTime ∘ _modification

----------------------------------------

{-| fstat file last status change time -}
status_change ∷ FStat → UTCTime
status_change = posixSecondsToUTCTime ∘ _status_change

----------------------------------------

{- | Rough 'n' ready stat output.  Feel free to improve this as time allows,
     it's just a textual representation, nothing should be parsing it. -}
instance Printable FStat where
  print s = P.text $
    T.unlines [ [fmt|%-15w\tSize: %d|] (ftype s) (size s)
              , [fmt|Maj/Min: %d,%d\tDevice: %w\tInode: %d\tLinks: %d|]
                   (dev_major s) (dev_minor s) (dev_id s) (inode s) (nlinks s)
              , [fmt|Access: %04o\tUid: %d\tGid: %d|]
                           (perms s) (owner s) (group s)
              , [fmt|Access: %Z|] (access s)
              , [fmt|Modify: %Z|] (modification s)
              , [fmt|Change: %Z|] (status_change s)
              ]

----------------------------------------

{-| create an FStat record from a FileStatus instance -}
mkfstat ∷ FileStatus → FStat
mkfstat s = FStat { _ftype          = fileType s
                  , _dev_id         = deviceID s
                  , _special_dev_id = specialDeviceID s
                  , _inode          = fileID s
                  , _fmode          = fileMode s
                  , _nlinks         = linkCount s
                  , _owner          = fileOwner s
                  , _group          = fileGroup s
                  , _size           = fromIntegral $ fileSize s
                  , _access         = accessTimeHiRes s
                  , _modification   = modificationTimeHiRes s
                  , _status_change  = statusChangeTimeHiRes s
                  }

--------------------

{-| an example FStat, for testing & mocking, etc. -}
sampleLStat0 ∷ FStat
sampleLStat0 =
  FStat SymbolicLink 5 0 224 00120777 1 0 0 15 94694400 94694400 94694400

----------------------------------------

{-| fstat user perms -}
permsUser ∷ FStat → Word8
permsUser st = fromIntegral $ (perms st) .&. 0o700 .>>. 6

----------------------------------------

{-| fstat group perms -}
permsGroup ∷ FStat → Word8
permsGroup st = fromIntegral $ (perms st) .&. 0o070 .>>. 3

----------------------------------------

{-| fstat other perms -}
permsOther ∷ FStat → Word8
permsOther st = fromIntegral $ (perms st) .&. 0o007

----------------------------------------

{-| single-character representation of the filetype; e.g., 'd' for directory -}
ftypeLSTxt ∷ FStat → T.Text
ftypeLSTxt st = let {- ftype single character) -}
                    ftype_sc BlockDevice     = "b"
                    ftype_sc CharacterDevice = "c"
                    ftype_sc Directory       = "d"
                    ftype_sc NamedPipe       = "p"
                    ftype_sc RegularFile     = "-"
                    ftype_sc Socket          = "s"
                    ftype_sc SymbolicLink    = "l"
                in  [fmt|%t|] (ftype_sc $ ftype st)


----------------------------------------

{-| render the brwxr-xr-- bit of an 'ls'-style output line -}
permLSTxt ∷ FStat → T.Text
permLSTxt st =
  let p = perms st
      -- '-' for no perm; c for regular perm (r/w/x); upper case s for irregular
      -- perm without c (setUserID/setGroupID: S || sticky bit: T); lower case
      -- s for irregular perm with c
      t'' c i s i' n = [fmt|%t|] (case (i .&. n ≡ 0, i' .&. p ≡ 0) of
                                    (True, True ) → "-"
                                    (True, False) → T.toUpper s
                                    (False,True ) → c
                                    (False,False) → s)
      -- Simple mask to character, c is character, i is bitmask to match
      -- like t'' but using ⵥ for the irregular char; which should never be
      -- used, since the mask for the irregular char is 0
      t' c i n = t'' c i "ⵥ" 0 n
      t s x n = -- Word16 (0b000-0b111) → rwx with s+t for uid/sticky bits
        mconcat [ t' "r" 4 n, t' "w" 2 n, t'' "x" 1 s x n ]
  in  [fmt|%t%t%t|] (t "s" 0o4000 $ permsUser st) (t "s" 0o2000 $ permsGroup st)
                    (t "t" 0o1000 $ permsOther st)

-- that's all, folks! ----------------------------------------------------------

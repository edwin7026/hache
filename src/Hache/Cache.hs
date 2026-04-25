module Hache.Cache where

import Data.Word (Word64)
import Data.Bits (countTrailingZeros, (.&.), shiftR, bit)

import Hache.CommonTypes (Addr(..))

-- new types for cache operations
newtype Tag         = Tag       Word64  deriving (Show, Eq, Ord)
newtype SetIndex    = SetIndex  Int     deriving (Show, Eq, Ord)
newtype Offset      = Offset    Int     deriving (Show, Eq, Ord)
newtype Way         = Way       Int     deriving (Show, Eq, Ord)

-- Address decomposition
data AddrFields = AddrFields
    { addrTag     :: Tag
    , addrSet     :: SetIndex
    , addrOffset  :: Offset
    } deriving (Show)

-- A data cache line
data DCacheLine = DCacheLine
    { lineTag     :: Tag
    , lineDirty   :: Bool
    } deriving (Show)

-- Cache configuration
data CacheConfig = CacheConfig
    { cfgName         :: String
    , cfgSize         :: Int
    , cfgAssoc        :: Int
    , cfgLineSize     :: Int
    } deriving (Show)

data Cache = Cache
    { cacheName         :: String
    , cacheLinebits     :: Int
    , cacheSetBits      :: Int
    } deriving(Show)

-- build a cache based on the given cache config
mkCache :: CacheConfig -> Cache
mkCache cfg
    | not (isPow2 (cfgLineSize cfg))    = error "block size must be power of 2"
    | not (isPow2 numSets)              = error "number of sets should be a power of 2"
    | setRem /= 0                       = error "cache size should be divisible by assoc*block"
    | otherwise = Cache
        { cacheName     = cfgName cfg
        , cacheLinebits = countTrailingZeros lineSize
        , cacheSetBits  = countTrailingZeros numSets
        }
    where
        lineSize = cfgLineSize cfg
        (numSets, setRem) = cfgSize cfg `divMod` (cfgAssoc cfg * lineSize)
        isPow2 n = n > 0 && n .&. (n - 1) == 0

-- decompose an address to tag, set and offset based on the cache configuration
addrDecompose :: Addr -> Cache -> AddrFields
addrDecompose (Addr w) cache = AddrFields
    { addrTag       = Tag (w `shiftR` (cacheLinebits cache + cacheSetBits cache))
    , addrSet       = SetIndex (fromIntegral ((w `shiftR` cacheLinebits cache) .&. (bit (cacheSetBits cache) - 1)))
    , addrOffset    = Offset (fromIntegral (w .&. (bit (cacheLinebits cache) - 1)))
    }

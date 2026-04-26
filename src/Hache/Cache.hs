module Hache.Cache where

import Data.Word (Word64)
import Data.Bits (countTrailingZeros, (.&.), shiftR, bit)

import Hache.CommonTypes (Addr(..))

-- new types for cache operations
newtype Tag         = Tag       Word64  deriving (Show, Eq, Ord)
newtype SetIndex    = SetIndex  Int     deriving (Show, Eq, Ord)
newtype Offset      = Offset    Int     deriving (Show, Eq, Ord)
newtype Way         = Way       Int     deriving (Show, Eq, Ord)

-- address decomposition
data AddrFields = AddrFields
    { addrTag     :: Tag
    , addrSet     :: SetIndex
    , addrOffset  :: Offset
    } deriving (Show)

-- a data cache line
data DCacheLine = DCacheLine
    { lineTag     :: Tag
    , lineDirty   :: Bool
    } deriving (Show)

-- a data cache set
newtype DCacheSet = DCacheSet
    { setLines    :: [Maybe DCacheLine]
    } deriving (Show)

-- contstructor to create an empty set
emptySet :: Int -> DCacheSet
emptySet numWays = DCacheSet
    { setLines = replicate numWays Nothing}

-- cache configuration
data CacheConfig = CacheConfig
    { cfgName         :: String
    , cfgSize         :: Int
    , cfgAssoc        :: Int
    , cfgLineSize     :: Int
    } deriving (Show)

data Cache = Cache
    { cacheName         :: String
    , cacheSets         :: [DCacheSet]
    , cacheWays         :: Int
    , cacheLineBits     :: Int
    , cacheSetBits      :: Int
    } deriving(Show)

-- Request type and size of request
data ReqType = Load | Store deriving (Show)

-- Request Packet to DCache from Core
data DataRequest = DataRequest
    { addr      :: Addr
    , reqType   :: ReqType
    } deriving (Show)

-- response from lookup
data LookupResponse = CacheHit Way | CacheMiss

-- construct a cache based on the given cache config
mkCache :: CacheConfig -> Cache
mkCache cfg
    | not (isPow2 (cfgLineSize cfg))    = error "block size must be power of 2"
    | setRem /= 0                       = error "cache size should be divisible by assoc*block"
    | not (isPow2 numSets)              = error "number of sets should be a power of 2"
    | otherwise = Cache
        { cacheName     = cfgName cfg
        , cacheSets     = replicate numSets (emptySet (cfgAssoc cfg))
        , cacheWays     = cfgAssoc cfg
        , cacheLineBits = countTrailingZeros lineSize
        , cacheSetBits  = countTrailingZeros numSets
        }
    where
        lineSize = cfgLineSize cfg
        (numSets, setRem) = cfgSize cfg `divMod` (cfgAssoc cfg * lineSize)
        isPow2 n = n > 0 && n .&. (n - 1) == 0

-- cache operations

-- cache lookup
cacheLookup :: Cache -> DataRequest -> (Cache, LookupResponse)
cacheLookup cache req = (cache, lresponse) where
    lresponse = case hitWay of
        Just w  -> CacheHit (Way w)
        Nothing -> CacheMiss
    hitWay = foldr check Nothing (zip [0..] lset) where
        check :: (Int, Maybe DCacheLine) -> Maybe Int -> Maybe Int
        check (i, Just line) _      | tag == lineTag line = Just i
        check _             acc     = acc
    DCacheSet lset = cacheSets cache !! set
    SetIndex set = addrSet fields
    tag = addrTag fields
    fields = addrDecompose (addr req) cache

-- utility functions

-- decompose an address to tag, set and offset based on the cache configuration
addrDecompose :: Addr -> Cache -> AddrFields
addrDecompose (Addr w) cache = AddrFields
    { addrTag       = Tag (w `shiftR` (cacheLineBits cache + cacheSetBits cache))
    , addrSet       = SetIndex (fromIntegral ((w `shiftR` cacheLineBits cache) .&. (bit (cacheSetBits cache) - 1)))
    , addrOffset    = Offset (fromIntegral (w .&. (bit (cacheLineBits cache) - 1)))
    }

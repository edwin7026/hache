module Hache.CPU where

-- Import project modules
import Hache.CommonTypes (Addr(..))
import Hache.Cache

-- Request type and size of request
data ReqType = Load | Store | Fetch deriving (Show)

-- Request Packet to DCache from Core
data DataRequest = DataRequest
    { addr      :: Addr
    , reqType   :: ReqType
    } deriving (Show)

-- Just a list for dcache request buffer. Will be removed once we use
-- stream
dReqBufferLst :: [DataRequest]
dReqBufferLst =
    [ DataRequest (Addr 0x80000000) Load
    , DataRequest (Addr 0x80000004) Store
    ]

-- CPU Config
data CPU = CPU
    { hartID        :: Int
    , dReqBuffer    :: [DataRequest]
    , dCache        :: Cache
    } deriving (Show)

cacheConfig0 :: CacheConfig
cacheConfig0 = CacheConfig
    { cfgName       = "L1_i"
    , cfgSize       = 128
    , cfgAssoc      = 2
    , cfgLineSize   = 8
    }

-- build CPU augmented with cache
mkCPU0 :: CPU
mkCPU0 = CPU
    { hartID        = 0
    , dReqBuffer    = dReqBufferLst
    , dCache        = mkCache cacheConfig0
    }

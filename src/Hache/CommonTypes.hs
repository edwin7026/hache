module Hache.CommonTypes where

import Data.Word (Word64)
import Text.Printf (printf)

-- define a type for handling addresses
newtype Addr        = Addr      Word64  deriving (Eq, Ord)

-- print only in hex from for addresses
instance Show Addr where
    -- show :: Addr -> Str
    show (Addr w) = printf "0x%016x" w

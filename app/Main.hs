module Main where

import Hache.CPU
import Hache.Cache

printReqStream :: Cache -> [DataRequest] -> IO ()
printReqStream _ [] = putStrLn "\n"
printReqStream cache (x:xs) = do
    print x
    print (addrDecompose (addr x) cache)
    printReqStream cache xs

main :: IO ()
main = do
            print (dCache mkCPU0)
            printReqStream (dCache mkCPU0) (dReqBuffer mkCPU0)

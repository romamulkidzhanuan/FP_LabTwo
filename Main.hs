{-# LANGUAGE BangPatterns #-}

module Main where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Control.Concurrent.Async
import System.Environment
import Data.Time.Clock
import Text.Printf
import Control.DeepSeq
import Control.Exception (evaluate)
import Data.Word
import Data.Bits
import Data.List
import Data.Ord
import Data.Binary.Put

--------------------------------------------------------------------------------
-- Huffman
--------------------------------------------------------------------------------

data HuffmanTree
    = Leaf !Int !Word8
    | Node !Int HuffmanTree HuffmanTree

instance NFData HuffmanTree where
    rnf (Leaf _ _) = ()
    rnf (Node _ l r) = rnf l `seq` rnf r

weight :: HuffmanTree -> Int
weight (Leaf w _) = w
weight (Node w _ _) = w

freqs :: BL.ByteString -> M.Map Word8 Int
freqs = BL.foldl' (\m b -> M.insertWith (+) b 1 m) M.empty

buildTree :: M.Map Word8 Int -> HuffmanTree
buildTree m =
    build $ map (\(b,c) -> Leaf c b) (M.toList m)
  where
    build [t] = t
    build ts  =
        let sorted = sortBy (comparing weight) ts
            (a:b:rest) = sorted
            newNode = Node (weight a + weight b) a b
            insertByWeight n [] = [n]
            insertByWeight n (x:xs)
                | weight n <= weight x = n : x : xs
                | otherwise            = x : insertByWeight n xs
        in build (insertByWeight newNode rest)

buildCodes :: HuffmanTree -> M.Map Word8 [Bool]
buildCodes tree = go [] tree M.empty
  where
    go path (Leaf _ b) acc = M.insert b (reverse path) acc
    go path (Node _ l r) acc =
        let accL = go (False:path) l acc
        in  go (True:path) r accL

encodeBits :: M.Map Word8 [Bool] -> BL.ByteString -> [Bool]
encodeBits codes = concatMap lookupCode . BL.unpack
  where
    lookupCode b =
        case M.lookup b codes of
            Just bits -> bits
            Nothing   -> []

packBits :: [Bool] -> BL.ByteString
packBits bits = BL.pack (map bitsToWord8 (chunk8 bits))
  where
    chunk8 xs =
      let (a,b) = splitAt 8 xs
      in if null xs then [] else a : chunk8 b

    bitsToWord8 bs =
      let fill = bs ++ replicate (8 - length bs) False
      in foldl' setBitIf (0 :: Word8) (zip [7,6..0] fill)

    setBitIf acc (pos, True)  = setBit acc pos
    setBitIf acc (_,   False) = acc

--------------------------------------------------------------------------------
-- Chunking
--------------------------------------------------------------------------------

chunkCount :: Int
chunkCount = 8

splitChunks :: BL.ByteString -> [BL.ByteString]
splitChunks bs =
    let total = BL.length bs
        size = total `div` fromIntegral chunkCount
    in go size bs
  where
    go _ b | BL.null b = []
    go s b =
        let (c,r) = BL.splitAt s b
        in c : go s r

--------------------------------------------------------------------------------
-- Archive builder
--------------------------------------------------------------------------------

buildArchive :: BL.ByteString -> BL.ByteString
buildArchive payload = runPut $ do
    -- stored: tree not included here (simplified)
    putWord64be (fromIntegral (BL.length payload))
    putLazyByteString payload

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

main :: IO ()
main = do
    args <- getArgs
    case args of
        [input, output] -> do
            
            bs <- BL.readFile input
            let chunks = splitChunks bs

            let !freqmap = M.unionsWith (+) (map freqs chunks)
            let !tree    = buildTree freqmap
            let !codes   = buildCodes tree

            -- Sequential compression
            putStrLn "Sequential:"
            startSeq <- getCurrentTime
            seqBits <- evaluate $ force (concatMap (encodeBits codes) chunks)
            let seqPayload = packBits seqBits
            endSeq <- getCurrentTime
            BL.writeFile (output ++ ".seq.huff") (buildArchive seqPayload)
            let tSeq = realToFrac (diffUTCTime endSeq startSeq) :: Double
            printf "  %.3f s\n\n" tSeq

            -- Parallel compression
            putStrLn "Parallel:"
            startPar <- getCurrentTime
            parBits <- mapConcurrently (\c -> evaluate $ force (encodeBits codes c)) chunks
            let parPayload = packBits (concat parBits)
            endPar <- getCurrentTime
            BL.writeFile (output ++ ".par.huff") (buildArchive parPayload)
            let tPar = realToFrac (diffUTCTime endPar startPar) :: Double
            printf "  %.3f s\n" tPar

            putStrLn "\nDone."

        _ -> putStrLn "Usage: Huffman inputFile output"

module Main (main) where


import Encoder
import Grammar
import ObjectFile
import Optimizer
import Parser

import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString as B
import Data.Word (Word16)
import System.Environment (getArgs)
import System.Exit
import System.IO
import Text.Megaparsec


assemble :: [Extn] -> [Opt] -> FilePath -> FilePath -> IO ()
assemble extns opts inputPath outputPath = do
  content <- readFile inputPath
  case runParser (parseProgram extns) inputPath content of
    Left  err     -> do
      hPutStrLn stderr (errorBundlePretty err)
      exitWith (ExitFailure 1)
    Right program -> case encodeSecs (optimizeSecs opts (splitSecs program)) of
      Left  err    -> do
        hPutStrLn stderr (show err)
        exitWith (ExitFailure 1)
      Right object -> B.writeFile outputPath (B.pack (packBinaryObject object))


-- The members of a list whose bits are set in a flag word, where bit n stands for member n
fromBits :: [a] -> Word16 -> [a]
fromBits members bits = [member | (bitNum, member) <- zip [0..] members,
                                  (shiftR bits bitNum) .&. 0x1 == 0x1]


main :: IO ()
main = do
  args <- getArgs
  case args of
    [inputPath, outputPath, extnBitStr, optBitStr] -> assemble extns opts inputPath outputPath
      where extns = fromBits allExtns (read extnBitStr :: Word16)
            opts  = fromBits allOpts  (read optBitStr  :: Word16)
    _                                              -> exitWith (ExitFailure 1)

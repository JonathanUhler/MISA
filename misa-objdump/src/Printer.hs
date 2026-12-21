module Printer (printProgram) where


import Grammar

import Data.Char (toUpper)
import Data.List (intercalate)
import qualified Data.Map as Map
import Data.Word (Word8)
import Encoder (resolvePseudoInst)
import Numeric (showHex)
import Text.Printf (printf)


type Place = (Int, Int)


printProgram :: [Word8] -> Program -> String
printProgram binary stats = unlines (map printTuple (zip3 printedAddrs printedBinary printedStats))
  where places        = statPlaces stats
        labels        = labelPlaces stats places
        printedStats  = zipWith (printStat labels) places stats
        printedBinary = printBinary binary stats
        printedAddrs  = printAddrs stats places
        widestBinary  = maximum (map length printedBinary)
        printTuple    =
          \(a, b, s) -> intercalate "  " [a, b, replicate (widestBinary - length b) ' ', s]


statPlaces :: [Stat] -> [Place]
statPlaces = placeFrom 0 0
  where placeFrom _   _  []                              = []
        placeFrom sec _  (DirStat (SectionDir _) : rest) = (sec + 1, 0) : placeFrom (sec + 1) 0 rest
        placeFrom sec pc (stat : rest)                   =
          (sec, pc) : placeFrom sec (pc + statSize stat) rest


labelPlaces :: [Stat] -> [Place] -> Map.Map Place Label
labelPlaces stats places = Map.fromListWith (\_ old -> old)
                             [(place, label) | (LabelStat label, place) <- zip stats places]


showJriTarget :: Map.Map Place Label -> Place -> Imm -> String
showJriTarget _      _         (LabelImm _ label) = label
showJriTarget labels (sec, pc) (IntImm _ offset)  = case Map.lookup (sec, target) labels of
  Just label                           -> label
  Nothing | target >= 0 && target <= 0xFFFF -> printf "0x%04X" target
          | otherwise                       -> printf "PC%+d" (2 * offset)
  where target = pc + 2 * offset


printStat :: Map.Map Place Label -> Place -> Stat -> String
printStat labels place (InstStat inst)   = "    " ++ instStr
  where instStr = case inst of
          HaltInst rs          -> unwords ["HALT", show rs]
          AddInst  rd  rs1 rs2 -> unwords ["ADD",  show rd,  show rs1, show rs2]
          AdcInst  rd  rs1 rs2 -> unwords ["ADC",  show rd,  show rs1, show rs2]
          SubInst  rd  rs1 rs2 -> unwords ["SUB",  show rd,  show rs1, show rs2]
          SbbInst  rd  rs1 rs2 -> unwords ["SBB",  show rd,  show rs1, show rs2]
          AndInst  rd  rs1 rs2 -> unwords ["AND",  show rd,  show rs1, show rs2]
          OrInst   rd  rs1 rs2 -> unwords ["OR",   show rd,  show rs1, show rs2]
          XorInst  rd  rs1 rs2 -> unwords ["XOR",  show rd,  show rs1, show rs2]
          RrcInst  rd  rs      -> unwords ["RRC",  show rd,  show rs]
          SetInst  rd  imm     -> unwords ["SET",  show rd,  showImm imm]
          LdInst   rd  rsb off -> unwords ["LD",   show rd,  show rsb, showOffset off]
          StInst   rd  rsb off -> unwords ["ST",   show rd,  show rsb, showOffset off]
          RsrInst  csr rs1 rs2 -> unwords ["RSR",  show csr, show rs1, show rs2]
          WsrInst  csr rs1 rs2 -> unwords ["WSR",  show csr, show rs1, show rs2]
          JalInst  cmp rs1 rs2 -> unwords ["JAL",  show cmp, show rs1, show rs2]
          JriInst  cmp imm     -> unwords ["JRI",  show cmp, showJriTarget labels place imm]
          JmpInst  cmp rs1 rs2 -> unwords ["JMP",  show cmp, show rs1, show rs2]
          JmpCsrInst cmp csr   -> unwords ["JMP",  show cmp, show csr]
          -- Pseudo instructions
          Add2Inst rd1 rd2 rs1 rs2 rs3 rs4
            -> unwords ["ADD2", show rd1, show rd2, show rs1, show rs2, show rs3, show rs4]
          And2Inst rd1 rd2 rs1 rs2 rs3 rs4
            -> unwords ["AND2", show rd1, show rd2, show rs1, show rs2, show rs3, show rs4]
          CallInst imm         -> unwords ["CALL",  showImm imm]
          ClrInst              -> "CLR"
          CmpInst  rs1 rs2     -> unwords ["CMP",   show rs1, show rs2]
          DecInst  rs          -> unwords ["DEC",   show rs]
          GotoInst imm         -> unwords ["GOTO",  showImm imm]
          IncInst  rs          -> unwords ["INC",   show rs]
          JaliInst cmp imm     -> unwords ["JALI",  show cmp, showImm imm]
          JmpiInst cmp imm     -> unwords ["JMPI",  show cmp, showImm imm]
          MovInst   rd  rs     -> unwords ["MOV",   show rd,  show rs]
          Mov2Inst  rd1 rd2 rs1 rs2
            -> unwords ["MOV2", show rd1, show rd2, show rs1, show rs2]
          NopInst              -> "NOP"
          Or2Inst   rd1 rd2 rs1 rs2 rs3 rs4
            -> unwords ["or2", show rd1, show rd2, show rs1, show rs2, show rs3, show rs4]
          PopInst   rd         -> unwords ["POP",   show rd]
          Pop2Inst  rd1 rd2    -> unwords ["POP2",  show rd1, show rd2]
          PopsInst  csr        -> unwords ["POPS",  show csr]
          PushInst  rs         -> unwords ["PUSH",  show rs]
          Push2Inst rs1 rs2    -> unwords ["PUSH2", show rs1, show rs2]
          PushsInst csr        -> unwords ["PUSHS", show csr]
          RetInst              -> "RET"
          Rrc2Inst  rd1 rd2 rs1 rs2
            -> unwords ["RRC2", show rd1, show rd2, show rs1, show rs2]
          Set2Inst  rd1 rd2 imm
            -> unwords ["SET2", show rd1, show rd2, showImm imm]
          Sub2Inst  rd1 rd2 rs1 rs2 rs3 rs4
            -> unwords ["SUB2", show rd1, show rd2, show rs1, show rs2, show rs3, show rs4]
          Xor2Inst  rd1 rd2 rs1 rs2 rs3 rs4
            -> unwords ["XOR2", show rd1, show rd2, show rs1, show rs2, show rs3, show rs4]
          -- Syscall extension
          SyscallInst rs       -> unwords ["SYSCALL", show rs]
          RetsInst             -> "RETS"
          RetiInst             -> "RETI"
printStat _ _ (LabelStat label) = labelStr
  where labelStr = label ++ ":"
printStat _ _ (DirStat dir)     = dirStr
  where dirStr = "." ++ name ++ " " ++ operands
        (name, operands) = case dir of
          WordDir word     -> ("word",    showHexInt word)
          ArrayDir array   -> ("array",   unwords (map showHexInt array))
          AddrDir label    -> ("addr",    label)
          AsciiDir string  -> ("ascii",   string)
          AsciizDir string -> ("asciiz",  string)
          SpaceDir count   -> ("space",   showHexInt count)
          SectionDir label -> ("section", label)


showImm :: Imm -> String
showImm (IntImm _ int)     = showHexInt int
showImm (LabelImm _ label) = label


showHexInt :: Integral a => a -> String
showHexInt int = "0x" ++ map toUpper (showHex int "")


showOffset :: Int -> String
showOffset = show


printBinary :: [Word8] -> [Stat] -> [String]
printBinary []    _              = []
printBinary _     []             = []
printBinary bytes (stat : stats) = strBytes : printBinary otherBytes stats
  where takenBytes = take (statSize stat) bytes
        otherBytes = drop (statSize stat) bytes
        strBytes   = intercalate " " (map (printf "%02X") takenBytes)


statSize :: Stat -> Int
statSize (InstStat inst) = 2 * length (resolvePseudoInst inst)
statSize (LabelStat _)   = 0
statSize (DirStat dir)   = dirSize dir
  where dirSize (WordDir _)        = 1
        dirSize (ArrayDir array)   = length array
        dirSize (AddrDir _)        = 2
        dirSize (AsciiDir string)  = length string
        dirSize (AsciizDir string) = length string + 1
        dirSize (SpaceDir count)   = fromIntegral count
        dirSize (SectionDir _)     = 0


printAddrs :: [Stat] -> [Place] -> [String]
printAddrs stats places = zipWith printAddr stats places
  where printAddr (DirStat (SectionDir _)) _       = "      "
        printAddr (LabelStat _)            _       = "      "
        printAddr _                        (_, pc) = printf "0x%04X" pc

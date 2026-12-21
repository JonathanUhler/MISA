module Encoder (EncodeError(..),
                splitSecs,
                encodeSecs,
                resolvePseudoInst,
                statSize,
                layoutWith,
                uniqueLabels,
                labelAddrs,
                jriReaches) where


import Grammar
import ObjectFile

import Data.Char (ord)
import Data.Int (Int8)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16)


data EncodeError
  = JriTargetNotInSec Label Label
  | JriTargetOutOfRange Label Int
  | JriTargetOddDistance Label Int
  deriving Show


splitSecs :: Program -> [(Label, Program)]
splitSecs stats = Map.toList (Map.map reverse (splitAcc "text" stats Map.empty))
  where
    splitAcc :: Label -> Program -> Map.Map String Program -> Map.Map String Program
    splitAcc _ [] acc = acc
    splitAcc _ (DirStat (SectionDir newSec) : rest) acc =
      let newAcc = Map.insertWith (++) newSec [] acc
      in splitAcc newSec rest newAcc
    splitAcc currSec (stat : rest) acc =
      let newAcc = Map.insertWith (++) currSec [stat] acc
      in splitAcc currSec rest newAcc


resolvePseudoInsts :: Program -> Program
resolvePseudoInsts [] = []
resolvePseudoInsts (stat : stats) =
  case stat of
    (InstStat inst) -> (map InstStat (resolvePseudoInst inst)) ++ resolvePseudoInsts stats
    _                    -> stat : resolvePseudoInsts stats


resolvePseudoInst :: Inst -> [Inst]
resolvePseudoInst inst = case inst of
  -- Core pseudo instructions
  Add2Inst rd1 rd2 rs1 rs2 rs3 rs4
    -> [AddInst rd2 rs2 rs4, AdcInst rd1 rs1 rs3]
  And2Inst rd1 rd2 rs1 rs2 rs3 rs4
    -> [AndInst rd2 rs2 rs4, AndInst rd1 rs1 rs3]
  CallInst imm
    -> [SetInst RSCRATCH0 (highImm imm),
        SetInst RSCRATCH1 (lowImm imm),
        JalInst ALWAYS RSCRATCH0 RSCRATCH1]
  ClrInst
    -> [WsrInst FLAGS R0 R0]
  CmpInst rs1 rs2
    -> [SubInst R0 rs1 rs2]
  DecInst rs
    -> [AddInst R0 R0 R0, SbbInst rs rs R0]
  GotoInst imm
    -> [SetInst RSCRATCH0 (highImm imm),
        SetInst RSCRATCH1 (lowImm imm),
        JmpInst ALWAYS RSCRATCH0 RSCRATCH1]
  IncInst rs
    -> [SubInst R0 R0 R0, AdcInst rs rs R0]
  JaliInst cmp imm
    -> [SetInst RSCRATCH0 (highImm imm),
        SetInst RSCRATCH1 (lowImm imm),
        JalInst cmp RSCRATCH0 RSCRATCH1]
  JmpiInst cmp imm
    -> [SetInst RSCRATCH0 (highImm imm),
        SetInst RSCRATCH1 (lowImm imm),
        JmpInst cmp RSCRATCH0 RSCRATCH1]
  MovInst rd rs1
    -> [OrInst rd rs1 R0]
  Mov2Inst rd1 rd2 rs1 rs2
    -> [OrInst rd2 rs2 R0, OrInst rd1 rs1 R0]
  NopInst
    -> [SetInst R0 (IntImm Low 0x00)]
  Or2Inst rd1 rd2 rs1 rs2 rs3 rs4
    -> [OrInst rd2 rs2 rs4, OrInst rd1 rs1 rs3]
  PopInst rd
    -> [LdInst rd RSCRATCH1 1]
  Pop2Inst rd1 rd2
    -> [LdInst rd1 RSCRATCH1 1,
        LdInst rd2 RSCRATCH1 1]
  PopsInst csr
    -> [LdInst RSCRATCH0 RSCRATCH1 1,
        LdInst RSCRATCH1 RSCRATCH1 1,
        WsrInst csr RSCRATCH0 RSCRATCH1]
  PushInst rs
    -> [StInst rs RSCRATCH1 (-1)]
  Push2Inst rs1 rs2
    -> [StInst rs2 RSCRATCH1 (-1),
        StInst rs1 RSCRATCH1 (-1)]
  PushsInst csr
    -> [RsrInst csr RSCRATCH0 RSCRATCH1,
        StInst RSCRATCH1 RSCRATCH1 (-1),
        StInst RSCRATCH0 RSCRATCH1 (-1)]
  RetInst
    -> [JmpCsrInst ALWAYS RADDR]
  Rrc2Inst rd1 rd2 rs1 rs2
    -> [RrcInst rd1 rs1, RrcInst rd2 rs2]
  SallocInst rs
    -> [RsrInst SADDR RSCRATCH0 RSCRATCH1,
        SubInst RSCRATCH1 RSCRATCH1 rs,
        SbbInst RSCRATCH0 RSCRATCH0 R0,
        WsrInst SADDR RSCRATCH0 RSCRATCH1]
  SfreeInst rs
    -> [RsrInst SADDR RSCRATCH0 RSCRATCH1,
        AddInst RSCRATCH1 RSCRATCH1 rs,
        AdcInst RSCRATCH0 RSCRATCH0 R0,
        WsrInst SADDR RSCRATCH0 RSCRATCH1]
  Set2Inst rs1 rs2 imm
    -> [SetInst rs1 (highImm imm), SetInst rs2 (lowImm imm)]
  Sub2Inst rd1 rd2 rs1 rs2 rs3 rs4
    -> [SubInst rd2 rs2 rs4, SbbInst rd1 rs1 rs3]
  Xor2Inst rd1 rd2 rs1 rs2 rs3 rs4
    -> [XorInst rd2 rs2 rs4, XorInst rd1 rs1 rs3]
  -- System call extension
  RetsInst
    -> [JmpCsrInst ALWAYS RETSC]
  -- Interrupt extension
  RetiInst
    -> [JmpCsrInst ALWAYS RETIR]
  -- Base instructions
  _ -> [inst]
  where
    lowImm  (IntImm   _ n) = IntImm   Low  n
    lowImm  (LabelImm _ n) = LabelImm Low  n
    highImm (IntImm   _ n) = IntImm   High n
    highImm (LabelImm _ n) = LabelImm High n


extractCode :: Program -> Code
extractCode []                                       = []
extractCode (InstStat inst             : stats) = InstCode inst      : extractCode stats
extractCode (DirStat (WordDir word)    : stats) = LiteralCode [word] : extractCode stats
extractCode (DirStat (ArrayDir array)  : stats) = LiteralCode array  : extractCode stats
extractCode (DirStat (AddrDir _)       : stats) = LiteralCode hole   : extractCode stats
  where hole = [0x00, 0x00]
extractCode (DirStat (AsciiDir value)  : stats) = LiteralCode array  : extractCode stats
  where array = map (fromIntegral . ord) value
extractCode (DirStat (AsciizDir value) : stats) = LiteralCode array  : extractCode stats
  where array = (map (fromIntegral . ord) value) ++ [0x00]
extractCode (DirStat (SpaceDir size)   : stats) = LiteralCode array  : extractCode stats
  where array = replicate (fromIntegral size) (0x00 :: Word8)
extractCode (_                         : stats) = extractCode stats


extractSyms :: Program -> SymTable
extractSyms stats = getWithPc stats 0
  where
    getWithPc :: Program -> Word16 -> SymTable
    getWithPc [] _                              = []
    getWithPc (InstStat _            : rest) pc = getWithPc rest (pc + 2)
    getWithPc (DirStat (WordDir _)   : rest) pc = getWithPc rest (pc + 1)
    getWithPc (DirStat (ArrayDir a)  : rest) pc = getWithPc rest (pc + fromIntegral (length a))
    getWithPc (DirStat (AddrDir _)   : rest) pc = getWithPc rest (pc + 2)
    getWithPc (DirStat (AsciiDir v)  : rest) pc = getWithPc rest (pc + fromIntegral (length v))
    getWithPc (DirStat (AsciizDir v) : rest) pc = getWithPc rest (pc + fromIntegral (length v + 1))
    getWithPc (DirStat (SpaceDir s)  : rest) pc = getWithPc rest (pc + s)
    getWithPc (LabelStat label       : rest) pc = [Sym label pc] ++ getWithPc rest pc
    getWithPc (_                     : rest) pc = getWithPc rest (pc + 0)


extractRelocs :: Program -> RelocTable
extractRelocs statements = getWithPc statements 0
  where
    getWithPc :: Program -> Word16 -> RelocTable
    getWithPc [] _                              = []
    getWithPc (InstStat inst         : rest) pc = case extractLabelImm inst of
      Just (LabelImm part sec) -> [Reloc (fromPart part) (pc + 1) sec] ++ getWithPc rest (pc + 2)
      _                        -> getWithPc rest (pc + 2)
    getWithPc (DirStat (WordDir _)   : rest) pc = getWithPc rest (pc + 1)
    getWithPc (DirStat (ArrayDir a)  : rest) pc = getWithPc rest (pc + fromIntegral (length a))
    getWithPc (DirStat (AddrDir l)   : rest) pc = [loReloc, hiReloc] ++ getWithPc rest (pc + 2)
      where loReloc = Reloc LowReloc  pc       l
            hiReloc = Reloc HighReloc (pc + 1) l
    getWithPc (DirStat (AsciiDir v)  : rest) pc = getWithPc rest (pc + fromIntegral (length v))
    getWithPc (DirStat (AsciizDir v) : rest) pc = getWithPc rest (pc + fromIntegral (length v + 1))
    getWithPc (DirStat (SpaceDir s)  : rest) pc = getWithPc rest (pc + s)
    getWithPc (_                     : rest) pc = getWithPc rest pc

    extractLabelImm :: Inst -> Maybe Imm
    extractLabelImm (SetInst  _   label) = Just label
    extractLabelImm (Set2Inst _ _ label) = Just label
    extractLabelImm _                    = Nothing

    fromPart :: ImmPart -> RelocType
    fromPart Full = LowReloc
    fromPart Low  = LowReloc
    fromPart High = HighReloc


statSize :: Stat -> Int
statSize (InstStat inst)          = 2 * length (resolvePseudoInst inst)
statSize (DirStat (WordDir _))    = 1
statSize (DirStat (ArrayDir a))   = length a
statSize (DirStat (AddrDir _))    = 2
statSize (DirStat (AsciiDir v))   = length v
statSize (DirStat (AsciizDir v))  = length v + 1
statSize (DirStat (SpaceDir s))   = fromIntegral s
statSize _                        = 0


layoutWith :: [Int] -> [Int]
layoutWith = init . scanl (+) 0


uniqueLabels :: Program -> Set.Set Label
uniqueLabels stats = Map.keysSet (Map.filter (== 1) counts)
  where counts = Map.fromListWith (+) [(label, 1 :: Int) | LabelStat label <- stats]


labelAddrs :: Program -> [Int] -> Map.Map Label Int
labelAddrs stats addrs = Map.fromList [(label, addr) | (LabelStat label, addr) <- zip stats addrs,
                                                       Set.member label unique]
  where unique = uniqueLabels stats


jriInRange :: Int -> Bool
jriInRange distance = distance >= minDistance && distance <= maxDistance
  where minDistance = 2 * (fromIntegral (minBound :: Int8))
        maxDistance = 2 * (fromIntegral (maxBound :: Int8))


jriReaches :: Int -> Bool
jriReaches distance = even distance && jriInRange distance


resolveJris :: Label -> Program -> Either EncodeError Program
resolveJris secName stats = mapM resolve (zip stats addrs)
  where
    addrs  = layoutWith (map statSize stats)
    labels = labelAddrs stats addrs
    resolve (InstStat (JriInst cmp (LabelImm _ label)), addr) = case Map.lookup label labels of
      Nothing -> Left (JriTargetNotInSec label secName)
      Just target
        | not (jriInRange distance) -> Left (JriTargetOutOfRange label distance)
        | odd distance              -> Left (JriTargetOddDistance label distance)
        | otherwise                 -> Right (InstStat (JriInst cmp (IntImm Full (div distance 2))))
        where distance = target - addr
    resolve (stat, _) = Right stat


encoderCreateSec :: (Label, Program) -> Either EncodeError Sec
encoderCreateSec (name, statements) = do
  resolved <- resolveJris name (resolvePseudoInsts statements)
  let code   = extractCode resolved
      syms   = extractSyms resolved
      relocs = extractRelocs resolved
  return (Sec name code syms relocs)


encodeSecs :: [(Label, Program)] -> Either EncodeError BinaryObject
encodeSecs = mapM encoderCreateSec

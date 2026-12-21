module Parser (parseProgram) where


import Grammar

import Data.Char
import qualified Data.Set as Set
import Data.Void
import Data.Word (Word8, Word16)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L


type Parser = Parsec Void String


extnForOp :: Op -> Maybe Extn
extnForOp SYSCALL = Just SystemCallExtn
extnForOp RETS    = Just SystemCallExtn
extnForOp RETI    = Just InterruptExtn
extnForOp _       = Nothing

-- The extensions a special register belongs to. A register is available when any of its extensions
-- is enabled, and a register with no extensions belongs to the core architecture.
extnsForCsr :: CsrReg -> [Extn]
extnsForCsr RETSC = [SystemCallExtn]
extnsForCsr RETIR = [InterruptExtn]
extnsForCsr RSCIR = [InterruptExtn]
extnsForCsr MPUCF = [PrivilegeExtn]
extnsForCsr CNTXT = [SystemCallExtn, InterruptExtn, PrivilegeExtn]
extnsForCsr _     = []


reservedOps :: [Extn] -> [(String, Op)]
reservedOps extns = [(map toLower (show o), o) | o <- [minBound..maxBound :: Op],
                                                 maybe True (`elem` extns) (extnForOp o)]

reservedGpRegs :: [(String, GpReg)]
reservedGpRegs = [(map toLower (show r), r) | r <- [minBound..maxBound :: GpReg]]

reservedWideRegs :: [(String, WideReg)]
reservedWideRegs = [(map toLower (show w), w) | w <- [minBound..maxBound :: WideReg]]

reservedCsrRegs :: [Extn] -> [(String, CsrReg)]
reservedCsrRegs extns = [(map toLower (show c), c) | c <- [minBound..maxBound :: CsrReg],
                                                     available (extnsForCsr c)]
  where available owners = null owners || any (`elem` extns) owners

reservedCmpFlags :: [(String, CmpFlag)]
reservedCmpFlags = [(map toLower (show f), f) | f <- [minBound..maxBound :: CmpFlag]]

reservedDirs :: [String]
reservedDirs = ["word", "array", "addr", "ascii", "asciiz", "space", "section"]

reservedIdentifiers :: [Extn] -> Set.Set String
reservedIdentifiers extns = Set.fromList (concat [map fst (reservedOps extns),
                                                  map fst reservedGpRegs,
                                                  map fst reservedWideRegs,
                                                  map fst (reservedCsrRegs extns),
                                                  map fst reservedCmpFlags,
                                                  reservedDirs])


skip :: Parser ()
skip = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")


lexeme :: Parser a -> Parser a
lexeme = L.lexeme skip


parseString :: String -> Parser String
parseString s = lexeme (string' s)


parseQuotedString :: Parser String
parseQuotedString = lexeme (char '"' *> someTill anySingle (char '"'))


parseInteger :: Parser Int
parseInteger = lexeme $ do
  sign <- option id (negate <$ char '-' <|> id <$ char '+')
  mag  <- try parseHex <|> try parseBin <|> try parseOct <|> parseDec
  return (sign mag)
  where parseHex = parseString "0x" *> L.hexadecimal
        parseBin = parseString "0b" *> L.binary
        parseOct = parseString "0o" *> L.octal
        parseDec = L.decimal


parseWord :: Parser Word8
parseWord = do
  int <- parseInteger <?> "integer literal"
  if int < -128 || int > fromIntegral (maxBound :: Word8) then
    fail ("integer literal " ++ show int ++ " is not representable as a word")
  else
    return (fromIntegral int)


parseDoubleWord :: Parser Word16
parseDoubleWord = do
  int <- parseInteger <?> "integer literal"
  if int < -32768 || int > fromIntegral (maxBound :: Word16) then
    fail ("integer literal " ++ show int ++ " is not representable as a double-word")
  else
    return (fromIntegral int)


parseIdentifier :: Parser String
parseIdentifier = lexeme
  (
    do
      first <- letterChar <|> char '_'
      rest  <- many (alphaNumChar <|> char '_')
      return (first : rest)
  )


parseThisIdent :: String -> Parser String
parseThisIdent expected = try $ do
  actual <- parseIdentifier
  if map toLower actual == map toLower expected then
    return expected
  else
    fail ("unexpected identifier")


parseUnreservedIdentifier :: [Extn] -> Parser String
parseUnreservedIdentifier extns = do
  ident <- parseIdentifier <?> "identifier"
  if Set.member (map toLower ident) (reservedIdentifiers extns) then
    fail ("reserved identifier '" ++ ident ++ "' cannot be used in this context")
  else
    return ident


parseNeverReservedIdentifier :: Parser String
parseNeverReservedIdentifier = parseUnreservedIdentifier allExtns


parseLabel :: Parser Label
parseLabel = (parseNeverReservedIdentifier <?> "label") <* char ':'


parseDir :: Parser Dir
parseDir = do
  _   <- char '.' <?> "directive"
  choice [WordDir    <$> (parseString "word"    *> parseWord),
          ArrayDir   <$> (parseString "array"   *> some parseWord),
          AddrDir    <$> (parseString "addr"    *> parseNeverReservedIdentifier),
          AsciizDir  <$> (parseString "asciiz"  *> parseQuotedString),
          AsciiDir   <$> (parseString "ascii"   *> parseQuotedString),
          SpaceDir   <$> (parseString "space"   *> parseDoubleWord),
          SectionDir <$> (parseString "section" *> parseNeverReservedIdentifier)]


parseLookup :: [(String, a)] -> String -> Parser a
parseLookup env symbol = do
  ident <- parseIdentifier <?> symbol
  case lookup (map toLower ident) env of
    Just x  -> return x
    Nothing -> fail $ "unknown " ++ symbol ++ " '" ++ ident ++ "'"


parseGpReg :: Parser GpReg
parseGpReg = parseLookup reservedGpRegs "general purpose register"


parseWideReg :: Parser (GpReg, GpReg)
parseWideReg = do
  wide <- parseLookup reservedWideRegs "register pair"
  case wide of
    RAB      -> return (RA, RB)
    RCD      -> return (RC, RD)
    REF      -> return (RE, RF)
    RUV      -> return (RU, RV)
    RWX      -> return (RW, RX)
    RYZ      -> return (RY, RZ)
    RSCRATCH -> return (RSCRATCH0, RSCRATCH1)
    R00      -> return (R0, R0)
    R0A      -> return (R0, RA)
    R0B      -> return (R0, RB)
    R0C      -> return (R0, RC)
    R0D      -> return (R0, RD)
    R0E      -> return (R0, RE)
    R0F      -> return (R0, RF)
    R0U      -> return (R0, RU)
    R0V      -> return (R0, RV)
    R0W      -> return (R0, RW)
    R0X      -> return (R0, RX)
    R0Y      -> return (R0, RY)
    R0Z      -> return (R0, RZ)
    R0T      -> return (R0, RT)


parseRegPair :: Parser (GpReg, GpReg)
parseRegPair = choice [try parseWideReg, (,) <$> parseGpReg <*> parseGpReg]


parseBaseReg :: Parser GpReg
parseBaseReg = try (fst <$> parseWideReg) <|> parseGpReg


parseOffset :: Parser Int
parseOffset = lexeme $ do
  sign <- option id (negate <$ char '-' <|> id <$ char '+')
  n    <- L.decimal
  let v = sign n
  if v < -8 || v > 7 then
    fail ("memory offset " ++ show v ++ " is out of range (-8 to 7)")
  else
    return v


parseCsrReg :: [Extn] -> Parser CsrReg
parseCsrReg extns = parseLookup (reservedCsrRegs extns) "special register"


parseCmpFlag :: Parser CmpFlag
parseCmpFlag = parseLookup reservedCmpFlags "comparison flag"


parseLowImm :: Parser Imm
parseLowImm = choice
  [
    IntImm   Low . fromIntegral <$> parseWord <?> "integer literal",
    LabelImm Low                <$> parseNeverReservedIdentifier <?> "label name"
  ]


parseLabelImm :: Parser Imm
parseLabelImm = LabelImm Full <$> parseNeverReservedIdentifier <?> "label name"


parseFullImm :: Parser Imm
parseFullImm = choice
  [
    IntImm   Full . fromIntegral <$> parseDoubleWord <?> "integer literal",
    LabelImm Full                <$> parseNeverReservedIdentifier <?> "label name"
  ]



coreInsts :: [Extn] -> [Parser Inst]
coreInsts extns =
  [
    -- Base instructions
    HaltInst <$> (parseThisIdent "halt" *> parseGpReg),
    AddInst  <$> (parseThisIdent "add"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    AdcInst  <$> (parseThisIdent "adc"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    SubInst  <$> (parseThisIdent "sub"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    SbbInst  <$> (parseThisIdent "sbb"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    AndInst  <$> (parseThisIdent "and"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    OrInst   <$> (parseThisIdent "or"   *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    XorInst  <$> (parseThisIdent "xor"  *> parseGpReg)   <*> parseGpReg <*> parseGpReg,
    RrcInst  <$> (parseThisIdent "rrc"  *> parseGpReg)   <*> parseGpReg,
    SetInst  <$> (parseThisIdent "set"  *> parseGpReg)   <*> parseLowImm,
    LdInst <$> (parseThisIdent "ld" *> parseGpReg) <*> parseBaseReg <*> parseOffset,
    StInst <$> (parseThisIdent "st" *> parseGpReg) <*> parseBaseReg <*> parseOffset,
    (\c (r1, r2) -> RsrInst c r1 r2)  <$> (parseThisIdent "rsr"  *> (parseCsrReg extns)) <*> parseRegPair,
    (\c (r1, r2) -> WsrInst c r1 r2)  <$> (parseThisIdent "wsr"  *> (parseCsrReg extns)) <*> parseRegPair,
    (\f (r1, r2) -> JalInst f r1 r2)  <$> (parseThisIdent "jal"  *> parseCmpFlag) <*> parseRegPair,
    try ((\f c -> JmpCsrInst f c)     <$> (parseThisIdent "jmp"  *> parseCmpFlag) <*> parseCsrReg extns),
    (\f (r1, r2) -> JmpInst f r1 r2)  <$> (parseThisIdent "jmp"  *> parseCmpFlag) <*> parseRegPair,
    JriInst <$> (parseThisIdent "jri" *> parseCmpFlag) <*> parseLabelImm,
    -- Pseudo instructions
    (\(rd1, rd2) (rs1, rs2) (rs3, rs4) -> Add2Inst rd1 rd2 rs1 rs2 rs3 rs4)
               <$> (parseThisIdent "add2" *> parseRegPair) <*> parseRegPair <*> parseRegPair,
    (\(rd1, rd2) (rs1, rs2) (rs3, rs4) -> And2Inst rd1 rd2 rs1 rs2 rs3 rs4)
               <$> (parseThisIdent "and2" *> parseRegPair) <*> parseRegPair <*> parseRegPair,
    CallInst   <$> (parseThisIdent "call" *> parseFullImm),
    ClrInst    <$   parseThisIdent "clr",
    CmpInst    <$> (parseThisIdent "cmp" *> parseGpReg) <*> parseGpReg,
    DecInst    <$> (parseThisIdent "dec" *> parseGpReg),
    GotoInst   <$> (parseThisIdent "goto" *> parseFullImm),
    IncInst    <$> (parseThisIdent "inc" *> parseGpReg),
    (\f i -> JaliInst f i) <$> (parseThisIdent "jali" *> parseCmpFlag) <*> parseFullImm,
    (\f i -> JmpiInst f i) <$> (parseThisIdent "jmpi" *> parseCmpFlag) <*> parseFullImm,
    MovInst    <$> (parseThisIdent "mov" *> parseGpReg) <*> parseGpReg,
    (\(rd1, rd2) (rs1, rs2) -> Mov2Inst rd1 rd2 rs1 rs2)
               <$> (parseThisIdent "mov2" *> parseRegPair) <*> parseRegPair,
    NopInst    <$   parseThisIdent "nop",
    (\(rd1, rd2) (rs1, rs2) (rs3, rs4) -> Or2Inst rd1 rd2 rs1 rs2 rs3 rs4)
               <$> (parseThisIdent "or2" *> parseRegPair) <*> parseRegPair <*> parseRegPair,
    PopInst    <$> (parseThisIdent "pop" *> parseGpReg),
    (\(rd1, rd2) -> Pop2Inst rd1 rd2) <$> (parseThisIdent "pop2" *> parseRegPair),
    PopsInst   <$> (parseThisIdent "pops" *> (parseCsrReg extns)),
    PushInst   <$> (parseThisIdent "push" *> parseGpReg),
    (\(rs1, rs2) -> Push2Inst rs1 rs2) <$> (parseThisIdent "push2" *> parseRegPair),
    PushsInst  <$> (parseThisIdent "pushs" *> (parseCsrReg extns)),
    RetInst    <$   parseThisIdent "ret",
    (\(rd1, rd2) (rs1, rs2) -> Rrc2Inst rd1 rd2 rs1 rs2)
               <$> (parseThisIdent "rrc2" *> parseRegPair) <*> parseRegPair,
    SallocInst <$> (parseThisIdent "salloc" *> parseGpReg),
    SfreeInst  <$> (parseThisIdent "sfree" *> parseGpReg),
    (\(r1, r2) i -> Set2Inst r1 r2 i) <$> (parseThisIdent "set2" *> parseRegPair) <*> parseFullImm,
    (\(rd1, rd2) (rs1, rs2) (rs3, rs4) -> Sub2Inst rd1 rd2 rs1 rs2 rs3 rs4)
               <$> (parseThisIdent "sub2" *> parseRegPair) <*> parseRegPair <*> parseRegPair,
    (\(rd1, rd2) (rs1, rs2) (rs3, rs4) -> Xor2Inst rd1 rd2 rs1 rs2 rs3 rs4)
               <$> (parseThisIdent "xor2" *> parseRegPair) <*> parseRegPair <*> parseRegPair
  ]


systemCallInsts :: [Parser Inst]
systemCallInsts =
  [
    SyscallInst <$> (parseThisIdent "syscall" *> parseGpReg),
    RetsInst    <$   parseThisIdent "rets"
  ]


interruptInsts :: [Parser Inst]
interruptInsts =
  [
    RetiInst <$ parseThisIdent "reti"
  ]


parseInst :: [Extn] -> Parser Inst
parseInst extns = choice ((coreInsts extns) <> systemCallParsers <> interruptParsers) <?> "instruction"
  where systemCallParsers = if elem SystemCallExtn extns then systemCallInsts else []
        interruptParsers  = if elem InterruptExtn  extns then interruptInsts  else []


parseStat :: [Extn] -> Parser Stat
parseStat extns =
  choice [InstStat  <$> (parseInst extns),
          DirStat   <$> parseDir,
          LabelStat <$> parseLabel]


parseProgram :: [Extn] -> Parser Program
parseProgram extns = (some (skip *> (parseStat extns) <* skip)) <* eof

{-# LANGUAGE OverloadedStrings #-}

{- |
 Module      : Text.TeXMath.Writers.MTEF
 Copyright   : Copyright (C) 2026
 License     : GNU GPL, version 2 or above

Write a supported subset of TeXMath expressions as MathType MTEF v5.
-}

module Text.TeXMath.Writers.MTEF (writeMTEF) where

import Data.Char (isDigit, ord)
import Data.List (stripPrefix)
import Data.Word (Word8)
import qualified Data.Text as T
import Text.TeXMath.MTEF (encodeHex, fixedDefs, putU16, putUnsigned)
import Text.TeXMath.Types
import Text.TeXMath.Writers.TeX (writeTeX)

data SizeState = FullSize | SubSize | Sub2Size
  deriving (Eq)

data ColorState = DefaultColor | BlackColor
  deriving (Eq)

data WriteState = WriteState
  { wsSize :: SizeState
  , wsColor :: ColorState
  }

data BigOpParts = BigOpParts Word8 (Maybe Exp) (Maybe Exp)

-- | Write MTEF as lowercase hexadecimal text for texmath's text-oriented API.
writeMTEF :: DisplayType -> [Exp] -> T.Text
writeMTEF _ exps = encodeHex $ writeMTEFBytes exps

-- | Build a complete MTEF byte stream with header, source, definitions, and body.
writeMTEFBytes :: [Exp] -> [Word8]
writeMTEFBytes exps =
  headerBytes <> sourceRecord <> fixedDefs <> writeEquationBody exps
  where
    source = T.unpack $ "TeX Input Language\0" <> compactTeX exps <> "\0"
    sourceRecord = 0x66 : either (const []) id (putUnsigned (length source))
                <> map (fromIntegral . ord) source

-- | Emit the MathType 7 header used by the reference samples.
headerBytes :: [Word8]
headerBytes = [0x05, 0x01, 0x00, 0x07, 0x08]
           <> map (fromIntegral . ord) "DSMT7\0"
           <> [0x01]

-- | Render the TeX source attachment in MathType's compact sample style.
compactTeX :: [Exp] -> T.Text
compactTeX = T.concat . map compactExp

-- | Render one expression for the embedded source future record.
compactExp :: Exp -> T.Text
compactExp exp' =
  case exp' of
    ENumber value -> value
    EIdentifier value -> compactTextToken value
    EMathOperator value -> compactMathOperator value
    ESymbol _ value -> compactTextToken value
    EGrouped values -> compactTeX values
    EFraction _ num den -> "\\frac{" <> compactExp num <> "}{" <> compactExp den <> "}"
    ESqrt value -> "\\sqrt{" <> compactExp value <> "}"
    ESub base sub -> compactExp base <> "_" <> compactScriptArg sub
    ESuper base sup -> compactExp base <> "^" <> compactScriptArg sup
    ESubsup base sub sup ->
      compactExp base <> "_" <> compactScriptArg sub <> "^" <> compactScriptArg sup
    EStyled TextBold values -> "\\mathbf{" <> compactTeX values <> "}"
    EStyled TextScript values -> "\\mathcal{" <> compactTeX values <> "}"
    EStyled TextDoubleStruck values -> "\\mathbb{" <> compactTeX values <> "}"
    EStyled _ values -> compactTeX values
    EOver _ base accent | isBarAccent accent -> "\\bar{" <> compactExp base <> "}"
    EOver _ base accent | isHatAccent accent -> "\\hat{" <> compactExp base <> "}"
    ESpace value | value >= 2 -> "\\qquad"
    ESpace _ -> "\\quad"
    EDelimited open close values ->
      "\\left" <> open <> compactTeX (map eitherToExp values) <> "\\right" <> close
    _ -> writeTeX [exp']

-- | Render a one-token identifier or symbol in MathType's source-record style.
compactTextToken :: T.Text -> T.Text
compactTextToken value =
  case T.uncons value of
    Just (ch, rest) | T.null rest ->
      maybe value id $ sourceCommand ch
    _ -> value

-- | Render a named operator, preserving operatorname for non-builtins.
compactMathOperator :: T.Text -> T.Text
compactMathOperator value
  | value `elem` builtinOperators = "\\" <> value
  | otherwise = "\\operatorname{" <> value <> "}"

-- | List operators MathType's TeX input keeps as bare commands.
builtinOperators :: [T.Text]
builtinOperators = ["arg", "exp", "ln", "log", "max", "min", "Pr"]

-- | Map Unicode tokens back to common LaTeX commands for the source attachment.
sourceCommand :: Char -> Maybe T.Text
sourceCommand ch =
  case ch of
    '\945' -> Just "\\alpha"
    '\946' -> Just "\\beta"
    '\947' -> Just "\\gamma"
    '\948' -> Just "\\delta"
    '\955' -> Just "\\lambda"
    '\960' -> Just "\\pi"
    '\961' -> Just "\\rho"
    '\967' -> Just "\\chi"
    '\969' -> Just "\\omega"
    '\916' -> Just "\\Delta"
    '\936' -> Just "\\Psi"
    '\1013' -> Just "\\epsilon"
    '\215' -> Just "\\times"
    '\8901' -> Just "\\cdot"
    '\8712' -> Just "\\in"
    '\8734' -> Just "\\infty"
    '\8592' -> Just "\\leftarrow"
    '\8230' -> Just "\\ldots"
    '\8800' -> Just "\\ne"
    '\8805' -> Just "\\geq"
    _ -> Nothing

-- | Render a script argument without braces when the sample style permits it.
compactScriptArg :: Exp -> T.Text
compactScriptArg exp'
  | isSimpleScriptArg exp' = compactExp exp'
  | otherwise = "{" <> compactExp exp' <> "}"

-- | Return true when a script argument can be written as a single TeX atom.
isSimpleScriptArg :: Exp -> Bool
isSimpleScriptArg (EIdentifier value) = T.length value == 1
isSimpleScriptArg (ENumber value) = T.length value == 1
isSimpleScriptArg (ESymbol _ value) = T.length value == 1
isSimpleScriptArg _ = False

-- | Write the top-level full-size line and equation terminator.
writeEquationBody :: [Exp] -> [Word8]
writeEquationBody exps
  | allTopLevelSpaces exps =
      [0x0a, 0x01, 0x00] <> concatMap writeBareSpace exps <> [0x00, 0x00]
  | startsWithEuclidMathOne exps =
      let body = fst (writeExpList FullSize initialWriteState exps)
      in [0x0a, 0x01, 0x00]
         <> euclidMathOneDefs
         <> colorDefBlack
         <> colorBlack
         <> dropLeadingEuclidMathOne body
         <> [0x00, 0x00]
writeEquationBody exps =
  [0x0a, 0x01, 0x00]
  <> colorDefBlack
  <> colorBlack
  <> fst (writeExpList FullSize initialWriteState exps)
  <> [0x00, 0x00]

-- | Start writing visible equation content at full size in black.
initialWriteState :: WriteState
initialWriteState = WriteState FullSize BlackColor

-- | Return true when the first visible expression needs Euclid Math One.
startsWithEuclidMathOne :: [Exp] -> Bool
startsWithEuclidMathOne (exp':_) = expStartsWithEuclidMathOne exp'
startsWithEuclidMathOne [] = False

-- | Inspect an expression's first visible child for Euclid Math One use.
expStartsWithEuclidMathOne :: Exp -> Bool
expStartsWithEuclidMathOne (EStyled TextScript _) = True
expStartsWithEuclidMathOne (EIdentifier "\1013") = True
expStartsWithEuclidMathOne (ESymbol _ "\1013") = True
expStartsWithEuclidMathOne (EGrouped (exp':_)) = expStartsWithEuclidMathOne exp'
expStartsWithEuclidMathOne (ESub base _) = expStartsWithEuclidMathOne base
expStartsWithEuclidMathOne (ESuper base _) = expStartsWithEuclidMathOne base
expStartsWithEuclidMathOne (ESubsup base _ _) = expStartsWithEuclidMathOne base
expStartsWithEuclidMathOne (EOver _ base _) = expStartsWithEuclidMathOne base
expStartsWithEuclidMathOne _ = False

-- | Remove the Euclid Math One definition when it was already emitted up front.
dropLeadingEuclidMathOne :: [Word8] -> [Word8]
dropLeadingEuclidMathOne bytes =
  case stripPrefix euclidMathOneDefs bytes of
    Just rest -> rest
    Nothing -> bytes

-- | Return true when MathType omits color records for pure spacing formulas.
allTopLevelSpaces :: [Exp] -> Bool
allTopLevelSpaces [] = False
allTopLevelSpaces xs = all isTopLevelSpace xs

-- | Detect a top-level spacing expression.
isTopLevelSpace :: Exp -> Bool
isTopLevelSpace (ESpace _) = True
isTopLevelSpace _ = False

-- | Write MathType's bare spacing character used by pure spacing formulas.
writeBareSpace :: Exp -> [Word8]
writeBareSpace (ESpace width) = [0x02, 0x00, 0x98, spaceByte, 0xef]
  where
    spaceByte | width >= 2 = 0x06
              | otherwise = 0x05
writeBareSpace _ = []

-- | Encode the RGB black color definition MathType emits before visible content.
colorDefBlack :: [Word8]
colorDefBlack = [0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]

-- | Write a sequence while restoring size and color between sibling expressions.
writeExpList :: SizeState -> WriteState -> [Exp] -> ([Word8], WriteState)
writeExpList currentSize state0 = go [] state0
  where
    go bytes state [] = (bytes, state)
    go bytes state (exp':rest) =
      let restoreSize = if wsSize state /= currentSize
                           then writeSize currentSize
                           else []
          state1 = state { wsSize = currentSize }
          restoreColor = if wsColor state1 /= BlackColor
                            then colorBlack
                            else []
          prefix = restoreSize <> restoreColor
      in case (bigOpParts exp', rest) of
           (Just parts, mainExp:rest') ->
             let (nextBytes, nextState) = writeBigOpTemplate currentSize parts mainExp
             in go (bytes <> prefix <> nextBytes) nextState rest'
           _ ->
             let (nextBytes, nextState) = writeExp currentSize exp'
             in go (bytes <> prefix <> nextBytes) nextState rest

-- | Write one expression and return the MathType size/color state left behind.
writeExp :: SizeState -> Exp -> ([Word8], WriteState)
writeExp currentSize exp' =
  case exp' of
    ENumber value -> writeTextAsChars currentSize value
    EIdentifier value -> writeTextAsChars currentSize value
    EMathOperator value -> (writeFunctionName value, WriteState currentSize BlackColor)
    ESymbol _ value -> writeTextAsChars currentSize value
    ESpace value -> writeSpace currentSize value
    EGrouped values -> writeExpList currentSize (WriteState currentSize BlackColor) values
    EFraction _ num den -> writeFraction currentSize num den
    ESqrt radicand -> writeSqrt currentSize radicand
    ESub base sub -> writeScript currentSize base (Just sub) Nothing
    ESuper base sup -> writeScript currentSize base Nothing (Just sup)
    ESubsup base sub sup -> writeScript currentSize base (Just sub) (Just sup)
    EStyled tt values -> writeStyled currentSize tt values
    EUnder True (EMathOperator name) sub ->
      writeScript currentSize (EMathOperator name) (Just sub) Nothing
    EOver _ base accent | isBarAccent accent -> writeEmbellished currentSize base 0x11
    EOver _ base accent | isHatAccent accent -> writeEmbellished currentSize base 0x09
    EDelimited open close values -> writeDelimited currentSize open close values
    _ -> writeTextAsChars currentSize (writeTeX [exp'])

-- | Write all characters in a text run as individual MTEF CHAR records.
writeTextAsChars :: SizeState -> T.Text -> ([Word8], WriteState)
writeTextAsChars currentSize text =
  (concatMap writeChar (T.unpack text), WriteState currentSize BlackColor)

-- | Write one MTEF CHAR record for the supported MathType styles.
writeChar :: Char -> [Word8]
writeChar ch
  | Just special <- specialChar ch = special
  | isSymbolChar ch =
      [0x02, 0x04, 0x86] <> putU16 mtcode <> [fromIntegral (ord ch)]
  | isFunctionChar ch =
      [0x02, 0x00, 0x82] <> putU16 (ord ch)
  | otherwise =
      [0x02, 0x00, if isDigit ch then 0x88 else 0x83] <> putU16 (ord ch)
  where
    mtcode = if ch == '-' then 0x2212 else ord ch

-- | Return exact MTEF records for command symbols used by the sample corpus.
specialChar :: Char -> Maybe [Word8]
specialChar ch =
  case ch of
    '\945' -> greekLower 0x03b1 'a'
    '\946' -> greekLower 0x03b2 'b'
    '\947' -> greekLower 0x03b3 'g'
    '\948' -> greekLower 0x03b4 'd'
    '\955' -> greekLower 0x03bb 'l'
    '\960' -> greekLower 0x03c0 'p'
    '\961' -> greekLower 0x03c1 'r'
    '\967' -> greekLower 0x03c7 'c'
    '\969' -> greekLower 0x03c9 'w'
    '\916' -> greekUpper 0x0394 'D'
    '\936' -> greekUpper 0x03a8 'Y'
    '\1013' -> Just $ euclidMathOneDefs <> [0x02, 0x04, 0x7f] <> putU16 0x03f5 <> [0xf2]
    '\8722' -> symbol 0x2212 0x2d
    '\215' -> symbol 0x00d7 0xb4
    '\8901' -> symbol 0x22c5 0xd7
    '\8712' -> symbol 0x2208 0xce
    '\8734' -> symbol 0x221e 0xa5
    '\8592' -> symbol 0x2190 0xac
    '\8230' -> symbol 0x2026 0xbc
    '\8800' -> symbol 0x2260 0xb9
    '\8805' -> symbol 0x2265 0xb3
    _ -> Nothing
  where
    greekLower mt pos = Just $ [0x02, 0x04, 0x84] <> putU16 mt <> [ascii pos]
    greekUpper mt pos = Just $ [0x02, 0x04, 0x85] <> putU16 mt <> [ascii pos]
    symbol mt pos = Just $ [0x02, 0x04, 0x86] <> putU16 mt <> [pos]
    ascii = fromIntegral . ord

-- | Detect operators MathType stores through Symbol font positions.
isSymbolChar :: Char -> Bool
isSymbolChar ch = ch `elem` ("+-=<>*" :: String)

-- | Detect punctuation MathType stores with function style.
isFunctionChar :: Char -> Bool
isFunctionChar ch = ch `elem` ("()[]{}|,.:;/" :: String)

-- | Write a function/operator name with the first character marked as start.
writeFunctionName :: T.Text -> [Word8]
writeFunctionName name =
  concat $ zipWith writeFunctionChar [0 :: Int ..] (T.unpack name)

-- | Write one function-name character.
writeFunctionChar :: Int -> Char -> [Word8]
writeFunctionChar index ch =
  [0x02, if index == 0 then 0x02 else 0x00, 0x82] <> putU16 (ord ch)

-- | Write a MathType spacing character closest to the requested TeXMath width.
writeSpace :: SizeState -> Rational -> ([Word8], WriteState)
writeSpace currentSize width =
  (colorDefault <> [0x02, 0x00, 0x98, spaceByte, 0xef],
   WriteState currentSize DefaultColor)
  where
    spaceByte | width >= 2 = 0x06
              | otherwise = 0x05

-- | Recognize texmath's big-operator limit expressions.
bigOpParts :: Exp -> Maybe BigOpParts
bigOpParts (EUnder True op lower) =
  (\selector -> BigOpParts selector (Just lower) Nothing) <$> bigOpSelector op
bigOpParts (EOver True op upper) =
  (\selector -> BigOpParts selector Nothing (Just upper)) <$> bigOpSelector op
bigOpParts (EUnderover True op lower upper) =
  (\selector -> BigOpParts selector (Just lower) (Just upper)) <$> bigOpSelector op
bigOpParts _ = Nothing

-- | Map a texmath big-operator symbol to MathType's template selector.
bigOpSelector :: Exp -> Maybe Word8
bigOpSelector (ESymbol Op "\8721") = Just 0x10
bigOpSelector (ESymbol Op "\8719") = Just 0x11
bigOpSelector _ = Nothing

-- | Write a MathType big-operator template with one following main term.
writeBigOpTemplate :: SizeState -> BigOpParts -> Exp -> ([Word8], WriteState)
writeBigOpTemplate currentSize (BigOpParts selector lower upper) mainExp =
  let (mainLine, _) = writeLine currentSize mainExp
      lowerLine = maybe writeNullLine (fst . writeLine currentSize) lower
      upperLine = maybe writeNullLine (fst . writeLine currentSize) upper
      variation = 0x40
                + if lower == Nothing then 0 else 0x10
                + if upper == Nothing then 0 else 0x20
  in ([0x03, 0x00, selector, variation, 0x00]
      <> colorDefault <> mainLine <> colorDefault <> lowerLine
      <> colorDefault <> upperLine <> colorDefault <> writeBigOpChar selector
      <> [0x00],
      WriteState currentSize BlackColor)

-- | Write the explicit operator glyph required by a big-operator template.
writeBigOpChar :: Word8 -> [Word8]
writeBigOpChar 0x11 = [0x02, 0x04, 0x86] <> putU16 0x220f <> [0xd5]
writeBigOpChar _ = [0x02, 0x04, 0x86] <> putU16 0x2211 <> [0xe5]

-- | Write a fraction template with numerator and denominator lines.
writeFraction :: SizeState -> Exp -> Exp -> ([Word8], WriteState)
writeFraction currentSize numerator denominator =
  let (numLine, numState) = writeLine currentSize numerator
      restore = if wsSize numState /= currentSize
                   then writeSize currentSize
                   else colorDefault
      (denLine, denState) = writeLine currentSize denominator
  in ([0x03, 0x00, 0x0b, 0x00, 0x00] <> colorDefault
      <> numLine <> restore <> denLine <> [0x00], denState)

-- | Write a square-root template with a null index slot.
writeSqrt :: SizeState -> Exp -> ([Word8], WriteState)
writeSqrt currentSize radicand =
  let (radLine, radState) = writeLine currentSize radicand
      subRestore = if wsSize radState /= SubSize then writeSize SubSize else []
  in ([0x03, 0x00, 0x0a, 0x00, 0x00] <> colorDefault <> radLine
      <> subRestore <> writeNullLine <> [0x00],
      WriteState SubSize DefaultColor)

-- | Write a postfix subscript, superscript, or combined script template.
writeScript :: SizeState -> Exp -> Maybe Exp -> Maybe Exp -> ([Word8], WriteState)
writeScript currentSize base sub sup =
  let (baseBytes, baseState) = writeExp currentSize base
      restoreBase = if wsSize baseState /= currentSize
                       then writeSize currentSize
                       else []
      selector = case (sub, sup) of
                   (Just _, Nothing) -> 0x1b
                   (Nothing, Just _) -> 0x1c
                   (Just _, Just _) -> 0x1d
                   (Nothing, Nothing) -> 0x00
      scriptSize = nextScriptSize currentSize
  in if selector == 0x00
        then (baseBytes, baseState)
        else writeScriptSlots currentSize scriptSize selector baseBytes restoreBase sub sup

-- | Write the slots belonging to a script template after the base expression.
writeScriptSlots :: SizeState -> SizeState -> Word8 -> [Word8] -> [Word8]
                 -> Maybe Exp -> Maybe Exp -> ([Word8], WriteState)
writeScriptSlots _ scriptSize selector baseBytes restoreBase sub sup =
  case (sub, sup) of
    (Just subExp, Nothing) ->
      let (subLine, subState) = writeLine scriptSize subExp
          separator = restoreScriptSeparator subState scriptSize
      in (baseBytes <> restoreBase <> colorDefault
          <> [0x03, 0x00, selector, 0x00, 0x00] <> writeSize scriptSize
          <> subLine <> separator <> writeNullLine <> [0x00],
          WriteState scriptSize DefaultColor)
    (Nothing, Just supExp) ->
      let (supLine, supState) = writeLine scriptSize supExp
      in (baseBytes <> restoreBase <> colorDefault
          <> [0x03, 0x00, selector, 0x00, 0x00] <> writeSize scriptSize
          <> writeNullLine <> supLine <> [0x00],
          WriteState scriptSize (wsColor supState))
    (Just subExp, Just supExp) ->
      let (subLine, subState) = writeLine scriptSize subExp
          separator = restoreScriptSeparator subState scriptSize
          (supLine, _) = writeLine scriptSize supExp
      in (baseBytes <> restoreBase <> colorDefault
          <> [0x03, 0x00, selector, 0x00, 0x00] <> writeSize scriptSize
          <> subLine <> separator <> supLine <> [0x00],
          WriteState scriptSize BlackColor)
    _ -> (baseBytes, WriteState scriptSize BlackColor)

-- | Return the next script size relative to the current MathType size.
nextScriptSize :: SizeState -> SizeState
nextScriptSize FullSize = SubSize
nextScriptSize SubSize = Sub2Size
nextScriptSize Sub2Size = Sub2Size

-- | Restore the expected separator state between subscript and superscript slots.
restoreScriptSeparator :: WriteState -> SizeState -> [Word8]
restoreScriptSeparator state scriptSize =
  (if wsSize state /= scriptSize then writeSize scriptSize else [])
  <> (if wsColor state /= DefaultColor then colorDefault else [])

-- | Write a non-empty LINE record around one slot expression.
writeLine :: SizeState -> Exp -> ([Word8], WriteState)
writeLine currentSize exp' =
  let (body, state) = writeExp currentSize exp'
  in ([0x01, 0x00] <> colorBlack <> body <> [0x00], state)

-- | Write MathType's placeholder line for absent script or root slots.
writeNullLine :: [Word8]
writeNullLine = [0x01, 0x01]

-- | Write a simple styled expression by applying the style to its characters.
writeStyled :: SizeState -> TextType -> [Exp] -> ([Word8], WriteState)
writeStyled currentSize tt exps =
  case (tt, flattenStyledChars exps) of
    (TextBold, Just chars) -> (concatMap writeBoldChar chars, WriteState currentSize BlackColor)
    (TextScript, Just chars) -> (concatMap writeScriptChar chars, WriteState currentSize BlackColor)
    (TextDoubleStruck, Just chars) ->
      (concatMap writeDoubleStruckChar chars, WriteState currentSize BlackColor)
    (TextSansSerif, Just chars) ->
      (concatMap writeSansSerifChar chars, WriteState currentSize BlackColor)
    _ -> writeExpList currentSize (WriteState currentSize BlackColor) exps

-- | Flatten a styled run when it contains only simple identifier or number text.
flattenStyledChars :: [Exp] -> Maybe [Char]
flattenStyledChars = fmap concat . mapM flattenStyledExp

-- | Flatten one expression inside a styled run.
flattenStyledExp :: Exp -> Maybe [Char]
flattenStyledExp (EIdentifier text) = Just $ T.unpack text
flattenStyledExp (ENumber text) = Just $ T.unpack text
flattenStyledExp (EGrouped exps) = flattenStyledChars exps
flattenStyledExp (EStyled _ exps) = flattenStyledChars exps
flattenStyledExp _ = Nothing

-- | Write one bold character record.
writeBoldChar :: Char -> [Word8]
writeBoldChar ch = [0x02, 0x00, 0x87] <> putU16 (ord ch)

-- | Write one calligraphic/script character record.
writeScriptChar :: Char -> [Word8]
writeScriptChar ch =
  euclidMathOneDefs
  <> ([0x02, 0x04, 0x7f] <> putU16 mtcode <> [pos])
  where
    (mtcode, pos) = mathcalCode ch

-- | Define the Euclid Math One encoding and font used for calligraphic letters.
euclidMathOneDefs :: [Word8]
euclidMathOneDefs =
  [ 0x13, 0x45, 0x75, 0x63, 0x6c, 0x69, 0x64, 0x4d, 0x61
  , 0x74, 0x68, 0x31, 0x00, 0x11, 0x07, 0x45, 0x75, 0x63
  , 0x6c, 0x69, 0x64, 0x20, 0x4d, 0x61, 0x74, 0x68, 0x20
  , 0x4f, 0x6e, 0x65, 0x00, 0x08, 0x06, 0x00
  ]

-- | Write one double-struck character record.
writeDoubleStruckChar :: Char -> [Word8]
writeDoubleStruckChar ch =
  [0x13, 0x45, 0x75, 0x63, 0x6c, 0x69, 0x64, 0x4d, 0x61
  ,0x74, 0x68, 0x32, 0x00, 0x11, 0x07, 0x45, 0x75, 0x63
  ,0x6c, 0x69, 0x64, 0x20, 0x4d, 0x61, 0x74, 0x68, 0x20
  ,0x54, 0x77, 0x6f, 0x00, 0x08, 0x06, 0x00]
  <> ([0x02, 0x04, 0x7f] <> putU16 mtcode <> [pos])
  where
    (mtcode, pos) = mathbbCode ch

-- | Write one sans-serif character through MathType's Arial font definition.
writeSansSerifChar :: Char -> [Word8]
writeSansSerifChar ch =
  arialDefs <> ([0x02, 0x00, 0x7f] <> putU16 (ord ch))

-- | Define the Arial font entry used by MathType for sans-serif text.
arialDefs :: [Word8]
arialDefs =
  [0x11, 0x05, 0x41, 0x72, 0x69, 0x61, 0x6c, 0x00, 0x08, 0x06, 0x00]

-- | Map a supported calligraphic character to Euclid Math One codes.
mathcalCode :: Char -> (Int, Word8)
mathcalCode 'F' = (0x2131, 0x46)
mathcalCode 'L' = (0x2112, 0x4c)
mathcalCode 'P' = (0xf10f, 0x50)
mathcalCode ch = (ord ch, fromIntegral (ord ch))

-- | Map a supported blackboard character to Euclid Math Two codes.
mathbbCode :: Char -> (Int, Word8)
mathbbCode 'I' = (0xf088, 0x49)
mathbbCode ch = (ord ch, fromIntegral (ord ch))

-- | Detect MathML/TeXMath's overbar accent shape.
isBarAccent :: Exp -> Bool
isBarAccent (ESymbol Accent "\8254") = True
isBarAccent _ = False

-- | Detect MathML/TeXMath's hat accent shape.
isHatAccent :: Exp -> Bool
isHatAccent (ESymbol Accent "\770") = True
isHatAccent _ = False

-- | Write a single-character embellishment when the base permits it.
writeEmbellished :: SizeState -> Exp -> Word8 -> ([Word8], WriteState)
writeEmbellished currentSize base embell =
  case singlePlainChar base of
    Just ch -> (writeEmbellishedChar ch embell, WriteState currentSize BlackColor)
    Nothing -> writeExp currentSize base

-- | Extract a single unstyled character from an accent base.
singlePlainChar :: Exp -> Maybe Char
singlePlainChar (EIdentifier text)
  | T.length text == 1 = Just $ T.head text
singlePlainChar (ENumber text)
  | T.length text == 1 = Just $ T.head text
singlePlainChar (EGrouped [exp']) = singlePlainChar exp'
singlePlainChar _ = Nothing

-- | Write one CHAR record with a single embellishment list.
writeEmbellishedChar :: Char -> Word8 -> [Word8]
writeEmbellishedChar ch embell =
  [0x02, 0x01, if isDigit ch then 0x88 else 0x83]
  <> putU16 (ord ch) <> [0x06, 0x00, embell, 0x00]

-- | Write a fence template for parenthesized or bracketed content.
writeDelimited :: SizeState -> T.Text -> T.Text -> [InEDelimited] -> ([Word8], WriteState)
writeDelimited currentSize open close values =
  case delimiterSelector open close of
    Just selector ->
      let content = map eitherToExp values
          (line, lineState) = writeLine currentSize (EGrouped content)
          restore = if wsSize lineState /= currentSize then writeSize currentSize else []
      in ([0x03, 0x00, selector, 0x03, 0x00] <> colorDefault <> line <> restore
          <> (if wsColor lineState /= BlackColor then colorBlack else [])
          <> writeDelimiterChar open <> writeDelimiterChar close <> [0x00],
          WriteState currentSize BlackColor)
    Nothing -> writeTextAsChars currentSize (open <> writeTeX (map eitherToExp values) <> close)

-- | Convert delimiter middle markers to ordinary symbols for fallback output.
eitherToExp :: InEDelimited -> Exp
eitherToExp (Right exp') = exp'
eitherToExp (Left value) = ESymbol Fence value

-- | Return the MathType selector for supported scalable delimiters.
delimiterSelector :: T.Text -> T.Text -> Maybe Word8
delimiterSelector "(" ")" = Just 0x01
delimiterSelector "[" "]" = Just 0x03
delimiterSelector _ _ = Nothing

-- | Write the explicit delimiter glyph kept at the end of a fence template.
writeDelimiterChar :: T.Text -> [Word8]
writeDelimiterChar value =
  case T.uncons value of
    Just (ch, _) -> [0x02, 0x00, 0x96] <> putU16 (ord ch)
    Nothing -> []

-- | Select the inherited/default color for template transitions.
colorDefault :: [Word8]
colorDefault = [0x0f, 0x00]

-- | Select the black color definition emitted near visible equation content.
colorBlack :: [Word8]
colorBlack = [0x0f, 0x01]

-- | Emit MathType's compact size record.
writeSize :: SizeState -> [Word8]
writeSize FullSize = [0x0a]
writeSize SubSize = [0x0b]
writeSize Sub2Size = [0x0c]

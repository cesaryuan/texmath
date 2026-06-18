{-# LANGUAGE OverloadedStrings #-}

{- |
 Module      : Text.TeXMath.Readers.MTEF
 Copyright   : Copyright (C) 2026
 License     : GNU GPL, version 2 or above

Read a supported subset of MathType MTEF v5 hexadecimal streams.
-}

module Text.TeXMath.Readers.MTEF (readMTEF) where

import Data.Bits ((.&.))
import Data.Char (chr, isAlpha, isDigit)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import qualified Data.Text as T
import Text.TeXMath.MTEF (decodeHex, fixedDefs)
import Text.TeXMath.Readers.TeX (readTeX)
import Text.TeXMath.Types
import Text.TeXMath.Unicode.ToTeX (getSymbolType)

-- | Parse MTEF hexadecimal text into TeXMath expressions.
readMTEF :: T.Text -> Either T.Text [Exp]
readMTEF input = do
  bytes <- decodeHex input
  let source = extractSource bytes
  body <- skipEnvelope bytes
  case parseMTEFBody body of
    Right objects
      | looksLikeLiteralTeX objects ->
          maybe (Right objects) readTeX source
      | otherwise -> Right objects
    Left err -> maybe (Left err) readTeX source

-- | Parse the visible MTEF equation body.
parseMTEFBody :: [Word8] -> Either T.Text [Exp]
parseMTEFBody body = do
  (objects, rest) <- parseObjects [] body
  case dropWhile (== 0x00) rest of
    [] -> Right objects
    _ -> Left "unexpected trailing bytes after MTEF equation"

-- | Extract MathType's embedded TeX source future record when present.
extractSource :: [Word8] -> Maybe T.Text
extractSource bytes =
  case skipHeader bytes of
    Left _ -> Nothing
    Right afterHeader -> sourceFromFutureRecords afterHeader

-- | Search future records for a TeX source attachment.
sourceFromFutureRecords :: [Word8] -> Maybe T.Text
sourceFromFutureRecords (tag:rest)
  | tag >= 100 =
      case readUnsigned rest of
        Right (len, afterLen) ->
          let payload = take len afterLen
              afterPayload = drop len afterLen
          in sourceFromPayload payload
             `orElse` sourceFromFutureRecords afterPayload
        Left _ -> Nothing
  | otherwise = Nothing
sourceFromFutureRecords [] = Nothing

-- | Decode a TeX Input Language future-record payload.
sourceFromPayload :: [Word8] -> Maybe T.Text
sourceFromPayload payload =
  case T.splitOn "\0" $ T.pack $ map (chr . fromIntegral) payload of
    ("TeX Input Language":source:_) -> Just source
    _ -> Nothing

-- | Prefer the left Maybe value, falling back to the right one.
orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just value) _ = Just value
orElse Nothing fallback = fallback

-- | Detect MTEF bodies that are merely literal TeX source text.
looksLikeLiteralTeX :: [Exp] -> Bool
looksLikeLiteralTeX (ESymbol _ "\\":EIdentifier "b":EIdentifier "e":_) = True
looksLikeLiteralTeX _ = False

-- | Skip the MTEF header, source future record, and fixed definition prefix.
skipEnvelope :: [Word8] -> Either T.Text [Word8]
skipEnvelope bytes = do
  afterHeader <- skipHeader bytes
  afterFuture <- skipFutureRecords afterHeader
  if fixedDefs `isPrefixOf` afterFuture
     then Right $ drop (length fixedDefs) afterFuture
     else Left "MTEF stream does not contain the expected MathType definition prefix"

-- | Skip a version 5 header and the null-terminated application key.
skipHeader :: [Word8] -> Either T.Text [Word8]
skipHeader (0x05:_:_:_:_:rest) =
  case break (== 0x00) rest of
    (_, 0x00:equationOptions:afterOptions) ->
      if equationOptions .&. 0xfe == 0
         then Right afterOptions
         else Left "unsupported MTEF equation option bits"
    _ -> Left "MTEF header has no null-terminated application key"
skipHeader _ = Left "MTEF stream is missing a version 5 header"

-- | Skip future records, such as MathType's TeX source attachment.
skipFutureRecords :: [Word8] -> Either T.Text [Word8]
skipFutureRecords bytes@(tag:rest)
  | tag >= 100 = do
      (len, afterLen) <- readUnsigned rest
      skipFutureRecords $ drop len afterLen
  | otherwise = Right bytes
skipFutureRecords [] = Left "MTEF ended before equation records"

-- | Parse an object list until an END record.
parseObjects :: [Exp] -> [Word8] -> Either T.Text ([Exp], [Word8])
parseObjects _ [] = Left "unterminated MTEF object list"
parseObjects acc (0x00:rest) = Right (acc, rest)
parseObjects acc bytes@(tag:rest)
  | isIgnorableTag tag = parseObjects acc =<< skipIgnorable bytes
  | tag == 0x01 = do
      (line, afterLine) <- parseLine rest
      parseObjects (acc <> line) afterLine
  | tag == 0x02 = do
      (exp', afterChar) <- parseChar rest
      parseObjects (appendExp acc exp') afterChar
  | tag == 0x03 = do
      (acc', afterTemplate) <- parseTemplate acc rest
      parseObjects acc' afterTemplate
  | otherwise = Left $ T.pack $ "unsupported MTEF record type: " <> show tag

-- | Parse one LINE record's option byte and object list.
parseLine :: [Word8] -> Either T.Text ([Exp], [Word8])
parseLine (options:rest)
  | options .&. 0x01 /= 0 = Right ([], rest)
  | otherwise = parseObjects [] rest
parseLine [] = Left "unterminated MTEF LINE record"

-- | Parse one CHAR record, including optional embellishments.
parseChar :: [Word8] -> Either T.Text (Exp, [Word8])
parseChar (options:typeface:rest) = do
  (mtcode, afterMtcode) <- readU16 rest
  let (fontPos, afterFont) =
        if options .&. 0x04 /= 0
           then case afterMtcode of
                  (pos:xs) -> (Just pos, xs)
                  [] -> (Nothing, [])
           else (Nothing, afterMtcode)
      exp0 = charToExp options typeface mtcode fontPos
  if options .&. 0x01 /= 0
     then parseEmbellishments exp0 afterFont
     else Right (exp0, afterFont)
parseChar _ = Left "unterminated MTEF CHAR record"

-- | Convert one decoded character payload into a TeXMath expression.
charToExp :: Word8 -> Word8 -> Int -> Maybe Word8 -> Exp
charToExp options typeface mtcode _fontPos
  | options .&. 0x02 /= 0 = EMathOperator $ T.singleton ch
  | typeface == 0x98 = spaceExp mtcode
  | typeface == 0x7f || typeface == 0x7e =
      explicitFontExp mtcode ch
  | typeface == 0x87 = boldExp ch
  | typeface == 0x89 = EStyled TextSansSerif [plainCharExp ch]
  | typeface == 0x82 && isAlpha ch = EMathOperator $ T.singleton ch
  | typeface == 0x88 = ENumber $ T.singleton ch
  | typeface == 0x86 = ESymbol (symbolType ch) $ T.singleton ch
  | typeface == 0x84 || typeface == 0x85 = EIdentifier $ T.singleton ch
  | typeface == 0x82 && isFunctionPunctuation ch =
      ESymbol (symbolType ch) $ T.singleton ch
  | isAlpha ch = EIdentifier $ T.singleton ch
  | isDigit ch = ENumber $ T.singleton ch
  | otherwise = ESymbol (symbolType ch) $ T.singleton ch
  where
    ch = chr mtcode

-- | Decode MathType's fnSPACE width byte into TeXMath spacing.
spaceExp :: Int -> Exp
spaceExp mtcode
  | mtcode .&. 0xff == 0x06 = ESpace 2
  | otherwise = ESpace 1

-- | Decode explicit Euclid font characters into texmath styled expressions.
explicitFontExp :: Int -> Char -> Exp
explicitFontExp 0x2131 _ = EStyled TextScript [EIdentifier "F"]
explicitFontExp 0x2112 _ = EStyled TextScript [EIdentifier "L"]
explicitFontExp 0xf10f _ = EStyled TextScript [EIdentifier "P"]
explicitFontExp 0xf088 _ = EStyled TextDoubleStruck [EIdentifier "I"]
explicitFontExp 0x54 _ = EStyled TextSansSerif [EIdentifier "T"]
explicitFontExp _ ch = EIdentifier $ T.singleton ch

-- | Decode MathType's bold text style into texmath's existing bold shape.
boldExp :: Char -> Exp
boldExp ch = EStyled TextNormal [EStyled TextBold [plainCharExp ch]]

-- | Choose the ordinary texmath atom used inside a style wrapper.
plainCharExp :: Char -> Exp
plainCharExp ch
  | isDigit ch = ENumber $ T.singleton ch
  | otherwise = EIdentifier $ T.singleton ch

-- | Return a coarse TeX symbol type for parsed MTEF punctuation.
symbolType :: Char -> TeXSymbolType
symbolType '|' = Open
symbolType '\8901' = Ord
symbolType ch =
  case getSymbolType ch of
    Ord | ch `elem` ("([{|" :: String) -> Open
    Ord | ch `elem` (")]}" :: String) -> Close
    Ord | ch `elem` ("=<>+" :: String) -> Rel
    ty -> ty

-- | Append an expression while merging adjacent function-name fragments.
appendExp :: [Exp] -> Exp -> [Exp]
appendExp acc (EMathOperator value) =
  case unsnoc acc of
    Just (before, EMathOperator prior) -> before <> [EMathOperator (prior <> value)]
    _ -> acc <> [EMathOperator value]
appendExp acc (ENumber value) =
  case unsnoc acc of
    Just (before, ENumber prior) -> before <> [ENumber (prior <> value)]
    _ -> acc <> [ENumber value]
appendExp acc (ESymbol _ ".") =
  case unsnoc acc of
    Just (before, ENumber prior) -> before <> [ENumber (prior <> ".")]
    _ -> acc <> [ESymbol (symbolType '.') "."]
appendExp acc (ESymbol Bin "\8722")
  | startsUnary acc = acc <> [ESymbol Ord "\8722"]
appendExp acc accent@(ESymbol Accent _) =
  case unsnoc acc of
    Just (before, base) -> before <> [EOver False base accent]
    Nothing -> [accent]
appendExp acc exp' = acc <> [exp']

-- | Decide whether the next symbol starts a new unary expression.
startsUnary :: [Exp] -> Bool
startsUnary [] = True
startsUnary xs =
  case last xs of
    ESymbol Rel _ -> True
    ESymbol Open _ -> True
    ESymbol Pun _ -> True
    ESymbol Bin _ -> True
    _ -> False

-- | Recognize punctuation written in MathType's function typeface.
isFunctionPunctuation :: Char -> Bool
isFunctionPunctuation ch = ch `elem` ("()[]{}|,.:;/" :: String)

-- | Parse all embellments attached to a CHAR record.
parseEmbellishments :: Exp -> [Word8] -> Either T.Text (Exp, [Word8])
parseEmbellishments base (0x00:rest) = Right (base, rest)
parseEmbellishments base (0x06:0x00:embell:rest) =
  parseEmbellishments (applyEmbellishment embell base) rest
parseEmbellishments _ _ = Left "unterminated MTEF embellishment list"

-- | Convert a MathType embellishment code into an accent expression.
applyEmbellishment :: Word8 -> Exp -> Exp
applyEmbellishment 0x09 base = EOver False base (ESymbol Accent "\770")
applyEmbellishment 0x11 base = EOver False base (ESymbol Accent "\8254")
applyEmbellishment _ base = base

-- | Parse one TMPL record and either append or attach it to prior objects.
parseTemplate :: [Exp] -> [Word8] -> Either T.Text ([Exp], [Word8])
parseTemplate acc (_options:selector:variation:templateOptions:rest)
  | selector == 0x0b = do
      (num, afterNum) <- parseTemplateLine rest
      (den, afterDen) <- parseTemplateLine afterNum
      afterEnd <- consumeEnd afterDen
      Right (acc <> [EFraction NormalFrac (groupOrSingle num) (groupOrSingle den)], afterEnd)
  | selector == 0x0a = do
      (radicand, afterRadicand) <- parseTemplateLine rest
      (_, afterIndex) <- parseTemplateLine afterRadicand
      afterEnd <- consumeEnd afterIndex
      Right (acc <> [ESqrt (groupOrSingle radicand)], afterEnd)
  | selector `elem` [0x1b, 0x1c, 0x1d] =
      parseScriptTemplate selector acc rest
  | selector `elem` [0x10, 0x11] =
      parseBigOpTemplate selector acc rest
  | selector `elem` [0x01, 0x03] = do
      (content, afterContent) <- parseTemplateLine rest
      (open, afterOpen) <- parseDelimiterChar afterContent
      (close, afterClose) <- parseDelimiterChar afterOpen
      afterEnd <- consumeEnd afterClose
      let pieces = map Right content
      Right (acc <> [EDelimited open close pieces], afterEnd)
  | otherwise = do
      (items, afterItems) <- parseObjects [] rest
      Right (acc <> [EGrouped items], afterItems)
  where
    _ = variation
    _ = templateOptions
parseTemplate _ _ = Left "unterminated MTEF TMPL record"

-- | Parse one template slot after discarding color and size records.
parseTemplateLine :: [Word8] -> Either T.Text ([Exp], [Word8])
parseTemplateLine bytes = do
  afterIgnorable <- skipIgnorable bytes
  case afterIgnorable of
    0x01:rest -> parseLine rest
    _ -> Left "expected MTEF LINE record in template"

-- | Parse a postfix subscript, superscript, or combined script template.
parseScriptTemplate :: Word8 -> [Exp] -> [Word8] -> Either T.Text ([Exp], [Word8])
parseScriptTemplate selector acc rest =
  case unsnoc acc of
    Nothing -> Left "MTEF script template has no base expression"
    Just (before, base) -> do
      afterSize <- skipIgnorable rest
      let base' = collapseSingleGroup base
      case selector of
        0x1b -> do
          (sub, afterSub) <- parseLineAfterTag afterSize
          afterNull <- parseNullLineAfterIgnorable afterSub
          afterEnd <- consumeEnd afterNull
          let subExp = scriptGroupOrSingle sub
          Right (before <> subscriptedExp base' subExp, afterEnd)
        0x1c -> do
          afterNull <- parseNullLineAfterIgnorable afterSize
          (sup, afterSup) <- parseLineAfterTag afterNull
          afterEnd <- consumeEnd afterSup
          Right (before <> [ESuper base' (scriptGroupOrSingle sup)], afterEnd)
        0x1d -> do
          (sub, afterSub) <- parseLineAfterTag afterSize
          (sup, afterSup) <- parseTemplateLine afterSub
          afterEnd <- consumeEnd afterSup
          Right (before <> [ESubsup base' (scriptGroupOrSingle sub) (scriptGroupOrSingle sup)], afterEnd)
        _ -> Left "unknown MTEF script selector"

-- | Parse a summation or product template into texmath's limit operator form.
parseBigOpTemplate :: Word8 -> [Exp] -> [Word8] -> Either T.Text ([Exp], [Word8])
parseBigOpTemplate selector acc rest = do
  (main, afterMain) <- parseTemplateLine rest
  (lower, afterLower) <- parseTemplateLine afterMain
  (upper, afterUpper) <- parseTemplateLine afterLower
  afterOp <- consumeBigOpChar afterUpper
  afterEnd <- consumeEnd afterOp
  let op = bigOpExp selector
      limited = case (lower, upper) of
                  ([], []) -> op
                  (_, []) -> EUnder True op (groupOrSingle lower)
                  ([], _) -> EOver True op (groupOrSingle upper)
                  _ -> EUnderover True op (groupOrSingle lower) (groupOrSingle upper)
  Right (acc <> [limited] <> main, afterEnd)

-- | Consume MathType's explicit big-operator glyph slot.
consumeBigOpChar :: [Word8] -> Either T.Text [Word8]
consumeBigOpChar bytes = do
  afterIgnorable <- skipIgnorable bytes
  case afterIgnorable of
    0x02:rest -> snd <$> parseChar rest
    _ -> Left "expected MTEF big-operator CHAR"

-- | Return the texmath operator associated with a MathType big-op selector.
bigOpExp :: Word8 -> Exp
bigOpExp 0x11 = ESymbol Op "\8719"
bigOpExp _ = ESymbol Op "\8721"

-- | Convert scripts on function names into texmath's under-limit convention.
subscriptedExp :: Exp -> Exp -> [Exp]
subscriptedExp base sub =
  case limitedOperator base sub of
    Just exps -> exps
    Nothing -> [ESub base sub]

-- | Split or lower-limit function operators such as argmax and max.
limitedOperator :: Exp -> Exp -> Maybe [Exp]
limitedOperator (EMathOperator name) sub
  | Just prefix <- T.stripSuffix "max" name
  , not (T.null prefix) =
      Just [EMathOperator prefix, EUnder True (EMathOperator "max") sub]
  | name `elem` ["lim", "max", "min"] =
      Just [EUnder True (EMathOperator name) sub]
limitedOperator _ _ = Nothing

-- | Parse a LINE record when the record tag is still present.
parseLineAfterTag :: [Word8] -> Either T.Text ([Exp], [Word8])
parseLineAfterTag (0x01:rest) = parseLine rest
parseLineAfterTag _ = Left "expected MTEF LINE tag"

-- | Parse MathType's null LINE after optional size or color records.
parseNullLineAfterIgnorable :: [Word8] -> Either T.Text [Word8]
parseNullLineAfterIgnorable bytes = do
  afterIgnorable <- skipIgnorable bytes
  case afterIgnorable of
    0x01:0x01:rest -> Right rest
    _ -> Left "expected MTEF null LINE"

-- | Parse a delimiter glyph used at the end of a fence template.
parseDelimiterChar :: [Word8] -> Either T.Text (T.Text, [Word8])
parseDelimiterChar bytes = do
  afterIgnorable <- skipIgnorable bytes
  case afterIgnorable of
    0x02:rest -> do
      (exp', afterChar) <- parseChar rest
      case expText exp' of
        Just text -> Right (text, afterChar)
        Nothing -> Left "MTEF delimiter glyph is not textual"
    _ -> Left "expected MTEF delimiter CHAR"

-- | Extract plain text from a parsed delimiter expression.
expText :: Exp -> Maybe T.Text
expText (EIdentifier value) = Just value
expText (ENumber value) = Just value
expText (ESymbol _ value) = Just value
expText _ = Nothing

-- | Collapse a slot list into one expression.
groupOrSingle :: [Exp] -> Exp
groupOrSingle [exp'] = exp'
groupOrSingle exps = EGrouped exps

-- | Collapse a script slot while normalizing unary minus to texmath's shape.
scriptGroupOrSingle :: [Exp] -> Exp
scriptGroupOrSingle = collapseSingleGroup . groupOrSingle . normalizeScriptExps

-- | Remove a synthetic one-element group from script slots.
collapseSingleGroup :: Exp -> Exp
collapseSingleGroup (EGrouped [exp']) = exp'
collapseSingleGroup exp' = exp'

-- | Treat a leading script minus as unary rather than binary.
normalizeScriptExps :: [Exp] -> [Exp]
normalizeScriptExps (ESymbol Bin "\8722":rest) = ESymbol Ord "\8722" : rest
normalizeScriptExps exps = exps

-- | Consume one END record.
consumeEnd :: [Word8] -> Either T.Text [Word8]
consumeEnd (0x00:rest) = Right rest
consumeEnd _ = Left "expected MTEF END record"

-- | Detect records that affect formatting state but not the TeXMath AST.
isIgnorableTag :: Word8 -> Bool
isIgnorableTag tag = tag `elem` [0x08, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x13]

-- | Skip ignorable formatting and definition records.
skipIgnorable :: [Word8] -> Either T.Text [Word8]
skipIgnorable bytes@(tag:rest)
  | tag `elem` [0x0a, 0x0b, 0x0c, 0x0d, 0x0e] = skipIgnorable rest
  | tag == 0x0f = do
      (_, afterColor) <- readUnsigned rest
      skipIgnorable afterColor
  | tag == 0x10 = skipIgnorable $ drop 7 bytes
  | tag == 0x11 = do
      (_, afterIndex) <- readUnsigned rest
      skipIgnorable $ dropThroughNull afterIndex
  | tag == 0x13 = skipIgnorable $ dropThroughNull rest
  | tag == 0x08 = skipIgnorable $ drop 3 bytes
  | otherwise = Right bytes
skipIgnorable [] = Right []

-- | Drop bytes up to and including a null terminator.
dropThroughNull :: [Word8] -> [Word8]
dropThroughNull [] = []
dropThroughNull (0x00:rest) = rest
dropThroughNull (_:rest) = dropThroughNull rest

-- | Read MathType's variable-length unsigned integer.
readUnsigned :: [Word8] -> Either T.Text (Int, [Word8])
readUnsigned [] = Left "unterminated MTEF unsigned integer"
readUnsigned (0xff:lo:hi:rest) = Right (fromIntegral lo + 256 * fromIntegral hi, rest)
readUnsigned (0xff:_) = Left "truncated MTEF long unsigned integer"
readUnsigned (value:rest) = Right (fromIntegral value, rest)

-- | Read a little-endian 16-bit integer.
readU16 :: [Word8] -> Either T.Text (Int, [Word8])
readU16 (lo:hi:rest) = Right (fromIntegral lo + 256 * fromIntegral hi, rest)
readU16 _ = Left "truncated MTEF 16-bit integer"

-- | Split a list into its prefix and final element.
unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc xs = Just (init xs, last xs)

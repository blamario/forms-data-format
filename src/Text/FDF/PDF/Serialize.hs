{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Parsing of PDF XRefs
--
-- References: PDF 32000-1:2008 (PDF 1.7 specification):
--
-- * §7.5 – File structure (cross-reference tables and streams, incremental updates)

module Text.FDF.PDF.Serialize (applyUpdate, appendIncrementalUpdate, FieldEntry (..), KidSlot (..)) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import Data.Bits (shiftR)
import Data.Char (intToDigit)
import Data.Int (Int64)
import Data.List (findIndex, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word8)
import Numeric (showFFloat)
import qualified Codec.Compression.Zlib as Zlib

import Text.FDF (FieldContent (..))
import Text.FDF.PDF.Decrypt (Encryptor)
import Text.FDF.PDF.Types

-- ---------------------------------------------------------------------------
-- Applying updates

type UpdateAcc = Either String ([(ObjRef, Map ByteString PDFValue)], Int)

-- | Where a field's anonymous widget kids live: in their own indirect
-- objects, or directly in the field's @\/Kids@ array at the given index.
data KidSlot = KidIndirect ObjRef | KidDirect !Int
  deriving (Eq, Show)

-- | One field that an update can land on: its object, its dictionary, the
-- normal appearance states its own @\/AP@ offers, and — for a button field
-- whose widgets are anonymous kids — those kids with their dictionaries and
-- normal appearance states.
data FieldEntry = FieldEntry
  { entryRef    :: ObjRef
  , entryDict   :: Map ByteString PDFValue
  , entryStates :: [ByteString]
  , entryKids   :: [(KidSlot, Map ByteString PDFValue, [ByteString])]
  }

-- | Add a modified field entry for one leaf-value update.
--
-- The update says both what the new value is and which of the two kinds it is:
-- a 'FieldNameValue' is written as a PDF name (@\/V \/x@), a 'FieldValue' as a
-- string (@\/V (x)@).  A check box or radio button holds a name, the one naming
-- the appearance state to display; its 'FieldValue' equivalent is an empty value.
--
-- For a button field with anonymous widget kids (a radio group is the typical
-- case) the value goes to the field and each kid's @\/AS@ follows it: the kid
-- whose normal appearance offers the named state is switched to it, the others
-- to @\/Off@.  A value that names an @\/Opt@ export entry instead of an
-- appearance state is first translated to the matching kid's state name
-- ('optStateValue'), the way pdftk fills radio groups.  The kids' dictionaries
-- are separate objects when indirect, so they are emitted as updates of their
-- own.
applyUpdate
  :: Map (NonEmpty Text) FieldEntry
  -> UpdateAcc
  -> (NonEmpty Text, FieldContent)
  -> UpdateAcc
applyUpdate _pathMap (Left err) _ = Left err
applyUpdate pathMap (Right (objs, maxN)) (path, newContent) =
  case Map.lookup path pathMap of
    Nothing       -> Right (objs, maxN)  -- field not in PDF, skip
    Just entry
      -- Signature fields are never filled by machine: their /V holds (or
      -- will hold) the signature, applied by hand on a printed form or in a
      -- signing application.  Writing a plain value over it would turn the
      -- field into a meaningless text value.
      | Map.lookup "FT" (entryDict entry) == Just (PDFName "Sig") ->
          Right (objs, maxN)
    Just entry ->
      let pdfVal = optStateValue (entryDict entry) (entryKids entry) (newPDFValue (entryDict entry) newContent)
          (statedDict, asKidUpdates) = setAppearanceState (entryDict entry) (entryStates entry) (entryKids entry) pdfVal
          -- Rewriting the value leaves any pre-built appearance stream stale
          -- — pdftk fills of the CRA forms leave widgets whose /AP shows the
          -- digits of an older value — so it is dropped, from the field and
          -- from each widget kid, and the viewers rebuild the glyphs from
          -- /V.  (Button fields keep theirs: their appearances are per state
          -- and /AS just picks one.)
          dropAP | Map.lookup "FT" (entryDict entry) == Just (PDFName "Btn") = id
                 | otherwise                                                 = Map.delete "AP"
          newDict = dropAP statedDict
          kidUpdates
            | Map.lookup "FT" (entryDict entry) == Just (PDFName "Btn") = asKidUpdates
            | otherwise =
                [ (slot, dropAP kd, states)
                | (slot, kd, states) <- entryKids entry
                , Map.member "AP" kd ]
          parentObj = (entryRef entry, foldl' applyDirectKid (Map.insert "V" pdfVal newDict)
                         [(slot, kd) | (slot@(KidDirect _), kd, _) <- kidUpdates])
          kidObjs = [(r, kd) | (KidIndirect r, kd, _) <- kidUpdates]
      in if unchanged entry pdfVal
           then Right (objs, maxN)  -- already at the desired value; skip (idempotency)
           else Right (parentObj : kidObjs ++ objs, maxN)
  where
    applyDirectKid pd (KidDirect idx, kd) =
      case Map.lookup "Kids" pd of
        Just (PDFArray ks) -> Map.insert "Kids" (PDFArray (replaceAt idx (PDFDict kd) ks)) pd
        _                  -> pd
    replaceAt i x xs = [if j == i then x else y | (j, y) <- zip [0 ..] xs]

-- | The PDF value to store in @\/V@ for the given new content of the field
-- whose current dictionary is @d@.
--
-- The kind of the update decides the type: a 'FieldNameValue' becomes a 'PDFName'
-- and a 'FieldValue' a 'PDFString'.  (The field's type does not: an update
-- produced by 'parsePDF' carries the kind the field's value had, so a check box
-- whose value is the name @1@ asks for a name again.)
newPDFValue :: Map ByteString PDFValue -> FieldContent -> PDFValue
newPDFValue _ (FieldNameValue v) = PDFName (Text.encodeUtf8 v)
newPDFValue _ (FieldValue v)     = PDFString (encodePDFStringValue v)
newPDFValue d (Children _)       = fromMaybe PDFNull (Map.lookup "V" d)

-- | The value to store in a button field's @\/V@ for the requested one.
--
-- A radio group whose kids' on-state names differ from their export values
-- (the CRA forms: on-states @\/0@ and @\/1@ under @\/Opt [(1) (2)]@) must
-- store the /state name/ in @\/V@ — the specification's canonical form, and
-- what pdftk writes — while forms address their kids by export value.  So a
-- requested value that matches an @\/Opt@ entry is replaced by the matching
-- kid's on-state name, which 'setAppearanceState' then switches on, the
-- other kids off.  A value matching no @\/Opt@ entry is kept as is, and
-- still switches the kid offering it as an appearance state.
optStateValue
  :: Map ByteString PDFValue                            -- ^ the field's dictionary
  -> [(KidSlot, Map ByteString PDFValue, [ByteString])] -- ^ its anonymous widget kids
  -> PDFValue                                           -- ^ the requested value
  -> PDFValue
optStateValue d kids pv = fromMaybe pv $ do
  PDFArray opts <- Map.lookup "Opt" d
  guard (length opts == length kids)
  let requested = valueText pv
  guard (requested /= "")
  i <- findIndex ((== requested) . optText) opts
  let (_, _, states) = kids !! i
  state <- listToMaybe (filter (/= "Off") states)
  pure (PDFName state)
  where
    valueText (PDFName nm)  = Text.decodeLatin1 nm
    valueText (PDFString s) = decodePDFString s
    valueText _             = ""
    optText (PDFString s)   = decodePDFString s
    optText (PDFName nm)    = Text.decodeLatin1 nm
    optText _               = ""

-- | Would storing @pdfVal@ in the field leave it as it is?
--
-- The @\/V@ comparison is deliberately more than a byte comparison, because
-- the same value has many spellings and a form may use any of them:
--
--   * a field with no @\/V@ at all holds the empty value, which is also what
--     'parsePDF' reports for it;
--   * the empty value may be stored as a UTF-16BE string consisting of just the
--     BOM (@\\xFE\\xFF@), which Adobe LiveCycle writes.
--
-- Comparing raw bytes rewrote every such field on every fill.  The kids must
-- also be unchanged: a mere @\/V@ comparison would still switch them.
unchanged :: FieldEntry -> PDFValue -> Bool
unchanged entry pdfVal =
  null (snd kidChanges) && unchangedV (entryDict entry) pdfVal
  where
    kidChanges = setAppearanceState (entryDict entry) (entryStates entry) (entryKids entry) pdfVal
    unchangedV d pv =
      case (Map.lookup "V" d, pv) of
        (Nothing,                 PDFString new) -> Text.null (decodePDFString new)
        (Just (PDFString old),    PDFString new) -> decodePDFString old == decodePDFString new
        (Just (PDFName old),      PDFName new)   -> old == new
        (Just PDFNull,            PDFString new) -> Text.null (decodePDFString new)
        _                                        -> False

-- | Give a button field and its anonymous widget kids the appearance states
-- that go with the new value @pdfVal@, returning the field's dictionary and
-- the kids whose @\/AS@ changed.
--
-- A check box or radio button shows the appearance stream named by its @\/AS@
-- entry, /not/ whatever @\/V@ says; a viewer keeps displaying @\/AS \/Off@ after
-- a mere change of @\/V@.  The widget that offers the named state among its
-- normal appearance streams is switched to it, the other kids to @\/Off@, and
-- an empty value switches every kid to @\/Off@.  (This is what qpdf's
-- @setRadioButtonValue@ does.)
setAppearanceState
  :: Map ByteString PDFValue                            -- ^ the field's dictionary
  -> [ByteString]                                       -- ^ its own normal appearance states
  -> [(KidSlot, Map ByteString PDFValue, [ByteString])] -- ^ its anonymous widget kids
  -> PDFValue                                           -- ^ the new value
  -> (Map ByteString PDFValue, [(KidSlot, Map ByteString PDFValue, [ByteString])])
setAppearanceState d ownStates kids pdfVal
  | Map.lookup "FT" d /= Just (PDFName "Btn") = (d, [])
  | otherwise =
      let d' = case pdfVal of
            PDFName nm | nm `elem` ownStates -> Map.insert "AS" pdfVal d
            PDFString s | Text.null (decodePDFString s) && not (null ownStates) ->
                            Map.insert "AS" (PDFName "Off") d
            _ -> d
          kidUpdates =
            [ (slot, Map.insert "AS" (PDFName newState) kd, states)
            | (slot, kd, states) <- kids
            , let newState = setKidState states pdfVal
            , Map.lookup "AS" kd /= Just (PDFName newState) ]
      in (d', kidUpdates)
  where
    -- The state a kid shows for the value: the value itself when the kid's
    -- normal appearance offers it, /Off otherwise; the empty value is /Off.
    setKidState states pv = case pv of
      PDFName nm | nm `elem` states -> nm
                 | otherwise        -> "Off"
      PDFString s | Text.null (decodePDFString s) -> "Off"
      _                               -> "Off"

-- | Decode a raw PDF string (literal or hex) to 'Text'.
-- Strings starting with a UTF-16BE BOM are decoded accordingly; otherwise
-- Latin-1 (PDFDocEncoding) is assumed.
decodePDFString :: ByteString -> Text
decodePDFString bs
  | "\xFE\xFF" `BS.isPrefixOf` bs = Text.decodeUtf16BE (BS.drop 2 bs)
  | otherwise                      = Text.decodeLatin1 bs

-- ---------------------------------------------------------------------------
-- Incremental update writer

-- | Append new object versions and an updated cross-reference section to
-- @pdfBytes@.
--
-- The update is written in the same form as the cross-reference section it
-- supersedes: a cross-reference /stream/ when @prevIsStream@ is set (PDF 1.5+),
-- a traditional table otherwise.  Mixing the two is legal, but at least
-- Ghostscript refuses to open a document whose original cross-reference stream
-- is followed by a traditional table, and staying with one form keeps the
-- document uniform.  A cross-reference stream is itself an indirect object, so
-- the stream form needs the number of a free object slot for it (@newXrefObj@)
-- and the trailer's @\/Size@ must grow accordingly.
appendIncrementalUpdate
  :: Encryptor
  -> ByteString
  -> Int64                                           -- previous xref offset
  -> Bool                                            -- is the previous xref a stream?
  -> Map ByteString PDFValue                         -- original trailer
  -> [(ObjRef, Map ByteString PDFValue)]             -- updated objects
  -> ByteString
appendIncrementalUpdate enc pdfBytes prevXrefOff prevIsStream origTrailer updatedObjs =
  let baseLen  = fromIntegral (BS.length pdfBytes)
      -- Serialize each updated object and record its new offset.
      (objBlocks, offsets) = buildObjBlocks enc baseLen updatedObjs
      -- Build new trailer.
      origSize = fromMaybe 0 $ do
                   PDFInt n <- Map.lookup "Size" origTrailer
                   return n
  in LBS.toStrict $ BB.toLazyByteString $
       if prevIsStream
         then
            -- The cross-reference stream is the next free object slot.  Its own
            -- offset is known only once the objects before it are laid out.
            let newXrefObj  = origSize
                objsLen     = LBS.length (BB.toLazyByteString (mconcat objBlocks))
                newXrefOff  = baseLen + fromIntegral objsLen
                xrefObj     = buildXRefStreamObject newXrefObj newXrefOff (origSize + 1) prevXrefOff origTrailer offsets
            in  BB.byteString pdfBytes
                <> mconcat objBlocks
                <> xrefObj
                <> "startxref\n"
                <> BB.int64Dec newXrefOff <> "\n"
                <> "%%EOF\n"
         else
            let newXrefOff = baseLen + fromIntegral (LBS.length (BB.toLazyByteString (mconcat objBlocks)))
                newXref     = buildXRefSection offsets
                -- We reuse old object numbers, so /Size is unchanged.
                newTrailer  = buildTrailerSection origSize prevXrefOff origTrailer
            in  BB.byteString pdfBytes
                <> mconcat objBlocks
                <> BB.byteString newXref
                <> BB.byteString newTrailer
                <> "startxref\n"
                <> BB.int64Dec newXrefOff <> "\n"
                <> "%%EOF\n"

-- | Build the cross-reference stream object that supersedes the previous
-- cross-reference section: @N 0 obj << … >> stream … endstream endobj@.
--
-- Its dictionary doubles as the trailer, carrying the document-level entries of
-- the original one.  The stream data lists every updated object plus the
-- cross-reference stream object itself.  Per the specification (§7.6.2) the
-- data of a cross-reference stream is /never/ encrypted, whatever the
-- document's encryption; the object's strings (there are none but @\/ID@'s,
-- which are not strings of this object) are left alone for the same reason.
buildXRefStreamObject
  :: Int            -- ^ object number of this cross-reference stream
  -> Int64          -- ^ its offset in the file
  -> Int            -- ^ new \/Size
  -> Int64          -- ^ offset of the previous cross-reference section
  -> Map ByteString PDFValue   -- ^ original trailer
  -> [(ObjRef, Int64)]         -- ^ updated objects with their offsets
  -> BB.Builder
buildXRefStreamObject thisObj thisOff newSize prevOff origTrailer offsets =
  let entries  = sortOn fst (map (\((n, _), off) -> (n, off)) offsets) <> [(thisObj, thisOff)]
      sections = groupConsecutive entries
      -- Each section is an ascending run of consecutive object numbers.
      index    = concatMap sectionIndex sections
      sectionIndex []           = []
      sectionIndex grp@((n, _):_) = [PDFInt n, PDFInt (length grp)]
      rows     = BS.concat
        [ BS.pack (1 : word32BE off ++ [0, 0])   -- type 1 (in use), 4-byte offset, 2-byte generation 0
        | (_, off) <- entries ]
      dict = Map.fromList (trailerEntries newSize prevOff origTrailer) <>
             Map.fromList
               [ ("Type",    PDFName "XRef")
               , ("W",       PDFArray [PDFInt 1, PDFInt 4, PDFInt 2])
               , ("Index",   PDFArray index)
               , ("Filter",  PDFName "FlateDecode")
               ]
      compressed = LBS.toStrict (Zlib.compress (LBS.fromStrict rows))
      dict'      = Map.insert "Length" (PDFInt (BS.length compressed)) dict
  in  BB.intDec thisObj <> " 0 obj\n"
      <> serializeDict dict' <> "\n"
      <> "stream\n"
      <> BB.byteString compressed
      <> "\nendstream\nendobj\n"

word32BE :: Int64 -> [Word8]
word32BE n = [fromIntegral (n `shiftR` s) | s <- [24, 16, 8, 0]]

-- | The entries both forms of cross-reference section carry over from the
-- original one, plus @\/Size@ and @\/Prev@.
trailerEntries :: Int -> Int64 -> Map ByteString PDFValue -> [(ByteString, PDFValue)]
trailerEntries size prevOff origTrailer =
  [ ("Size", PDFInt size)
  , ("Prev", PDFInt (fromIntegral prevOff))
  ] <>
  -- Carry over document-level entries from the original trailer.
  -- /Encrypt and /ID must both be present when the source PDF is
  -- encrypted: /Encrypt tells readers to decrypt the original body
  -- objects (pages, fonts, etc.), and /ID is required by the
  -- Standard Security Handler algorithm to derive the file key
  -- (PDF spec §7.6.3.3 Algorithm 2).  Omitting either causes
  -- readers to either prompt for a password or fail to read the
  -- original page tree.
  --
  -- /XRefStm keeps hybrid-reference documents hybrid (§7.5.8.4): the
  -- classic table of such a document marks objects as free whose real
  -- locations the referenced cross-reference stream holds, so a reader
  -- that starts from the newest trailer alone needs it to find them.
  [ (k, v)
  | k <- ["Root", "Info", "Encrypt", "ID", "XRefStm"]
  , Just v <- [Map.lookup k origTrailer]
  ]

-- | Serialize updated objects and return (BB blocks, (objRef, offset) list).
buildObjBlocks
  :: Encryptor
  -> Int64
  -> [(ObjRef, Map ByteString PDFValue)]
  -> ([BB.Builder], [(ObjRef, Int64)])
buildObjBlocks enc startOff objs =
  let go _ [] = ([], [])
      go off ((ref@(n,g), dict) : rest) =
        let block   = serializeObj n g (encryptPDFValues enc n g dict)
            blockBS = LBS.toStrict (BB.toLazyByteString block)
            len     = fromIntegral (BS.length blockBS)
            (blocks, offsets) = go (off + len) rest
        in (block : blocks, (ref, off) : offsets)
  in go startOff objs

serializeObj :: Int -> Int -> Map ByteString PDFValue -> BB.Builder
serializeObj n g dict =
     BB.intDec n <> " " <> BB.intDec g <> " obj\n"
  <> serializeDict dict <> "\n"
  <> "endobj\n"

serializeDict :: Map ByteString PDFValue -> BB.Builder
serializeDict d =
  "<<\n" <> Map.foldlWithKey' go mempty d <> ">>"
  where
    go acc k v =
      acc <> "/" <> BB.byteString k <> " " <> serializeValue v <> "\n"

serializeValue :: PDFValue -> BB.Builder
serializeValue = \case
  PDFNull         -> "null"
  PDFBool True    -> "true"
  PDFBool False   -> "false"
  PDFInt n        -> BB.intDec n
  PDFReal r       -> BB.string7 (showFFloat Nothing r "")
  PDFName nm      -> "/" <> BB.byteString nm
  PDFString bs    -> serializePDFString bs
  PDFArray vs     -> "[" <> foldMap (\v -> serializeValue v <> " ") vs <> "]"
  PDFDict d       -> serializeDict d
  PDFRef n g      -> BB.intDec n <> " " <> BB.intDec g <> " R"

-- | Serialize a raw string value using parentheses notation (ASCII) or
-- angle-bracket hex notation (non-ASCII / binary).
serializePDFString :: ByteString -> BB.Builder
serializePDFString bs
  | isAsciiSafe bs = "(" <> BB.byteString (escapeLiteral bs) <> ")"
  | otherwise      = "<" <> BB.byteString (hexEncode bs) <> ">"
  where
    isAsciiSafe = BS.all (\w -> w >= 0x20 && w <= 0x7E
                              && w /= 0x28 && w /= 0x29 && w /= 0x5C)

-- | Escape special characters inside a PDF literal string.
escapeLiteral :: ByteString -> ByteString
escapeLiteral = BS.concatMap escape
  where
    escape 0x28 = "\\("
    escape 0x29 = "\\)"
    escape 0x5C = "\\\\"
    escape w    = BS.singleton w

-- | Encode a 'Text' value as a raw PDF string, using UTF-16BE for non-ASCII.
encodePDFStringValue :: Text -> ByteString
encodePDFStringValue t
  | Text.all isAsciiPrintable t = Text.encodeUtf8 t
  | otherwise                   = "\xFE\xFF" <> Text.encodeUtf16BE t
  where
    isAsciiPrintable c = c >= ' ' && c <= '~'

hexEncode :: ByteString -> ByteString
hexEncode = BS.concatMap
  (\w -> BSC.pack [intToDigit (fromIntegral (w `div` 16)),
                   intToDigit (fromIntegral (w `mod` 16))])

-- | Build the xref section for the incremental update.
-- Groups updated objects into consecutive subsections under a single
-- @xref@ keyword, as required by the PDF specification.
buildXRefSection :: [(ObjRef, Int64)] -> ByteString
buildXRefSection [] = ""
buildXRefSection offsets =
  let sorted  = sortOn fst (map (\((n, _), off) -> (n, off)) offsets)
  in BSC.pack $ "xref\n" <> concatMap renderSubsection (groupConsecutive sorted)
  where
    renderSubsection grp@((n, _) : _) =
      show n <> " " <> show (length grp) <> "\n"
        <> concatMap (\(_, off) -> padDec10 off <> " 00000 n\r\n") grp
    renderSubsection [] = ""

-- | Group object numbers with their offsets into runs of consecutive numbers.
groupConsecutive :: [(Int, Int64)] -> [[(Int, Int64)]]
groupConsecutive [] = []
groupConsecutive [x] = [[x]]
groupConsecutive (x@(n1, _) : rest@((n2, _) : _))
  | n2 == n1 + 1 = case groupConsecutive rest of
                     []          -> [[x]]
                     (grp : grps) -> (x : grp) : grps
  | otherwise    = [x] : groupConsecutive rest

padDec10 :: Int64 -> String
padDec10 n = let s = show n in replicate (10 - length s) '0' <> s

-- | Build the trailer section (without @startxref@ line).
buildTrailerSection
  :: Int
  -> Int64
  -> Map ByteString PDFValue
  -> ByteString
buildTrailerSection size prevOff origTrailer =
  LBS.toStrict $ BB.toLazyByteString $
    "trailer\n" <> serializeDict (Map.fromList (trailerEntries size prevOff origTrailer)) <> "\n"

-- | Encrypt all 'PDFString' leaf values in a dictionary using the given
-- 'Encryptor' (for a specific object number and generation number).
-- 'PDFName', 'PDFRef', and other non-string values are left unchanged.
encryptPDFValues :: Encryptor -> Int -> Int -> Map ByteString PDFValue -> Map ByteString PDFValue
encryptPDFValues enc n g = Map.map go
  where
    go (PDFString bs) = PDFString (enc n g bs)
    go (PDFArray vs)  = PDFArray  (map go vs)
    go (PDFDict d)    = PDFDict   (Map.map go d)
    go v              = v

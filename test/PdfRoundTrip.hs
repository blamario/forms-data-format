{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Integration tests for the PDF round-trip: parsePDF ∘ fillPDF ≈ id.
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.IORef (IORef, newIORef, modifyIORef, readIORef)
import Data.List (elemIndex, foldl', isPrefixOf, isSuffixOf, isInfixOf, nub, sort, (\\))
import Data.Maybe (fromJust, listToMaybe)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import Data.Word (Word8)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
#if defined(WITH_QPDF) || defined(WITH_PDFTK)
import Control.Exception (finally)
import System.Directory (findExecutable, getTemporaryDirectory, listDirectory, removeFile)
import qualified System.Directory
import System.Environment (lookupEnv)
import System.IO (hClose, openBinaryTempFile)
import System.Process (createProcess, proc, waitForProcess, CreateProcess (..), StdStream (..))
#endif

import Text.FDF (FDF (..), Field (..), FieldContent (..))
import qualified Text.FDF as FDF
import Text.FDF.PDF (PDF (..), parsePDF, fillPDF, serializePDF, fieldLabels)

-- ---------------------------------------------------------------------------
-- Minimal test PDF construction

-- | Build a minimal valid PDF-1.4 byte string from a list of object bodies.
-- Objects are numbered starting from 1 with generation 0.
makePDF :: [BS.ByteString] -> BS.ByteString
makePDF contents =
  let header  = "%PDF-1.4\n"
      objects = zip [1..] contents
      (body, offsets) = foldl' addObj (header, []) objects
      xrefOff = BS.length body
      nObjs   = length objects
      xref    = BSC.pack $
                  "xref\n0 " <> show (nObjs + 1) <> "\n"
                  <> "0000000000 65535 f\r\n"
                  <> concatMap (\off -> padDec10 off <> " 00000 n\r\n") (reverse offsets)
      trailer = BSC.pack $
                  "trailer\n<< /Size " <> show (nObjs + 1)
                  <> " /Root 1 0 R >>\nstartxref\n"
                  <> show xrefOff <> "\n%%EOF\n"
  in body <> xref <> trailer
  where
    addObj (acc, offs) (n, content) =
      let objBS = BSC.pack (show (n :: Int) <> " 0 obj\n")
                  <> content <> "\nendobj\n"
      in (acc <> objBS, BS.length acc : offs)
    padDec10 n =
      let s = show n in replicate (10 - length s) '0' <> s

-- | A minimal PDF with a single text field @TextField1@ with value @Hello@.
simplePDF :: BS.ByteString
simplePDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 6 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (TextField1) /V (Hello) /Rect [100 700 400 720] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  ]

-- | Like 'simplePDF' but the field @\/Rect@ uses fractional coordinates
-- whose @show@ representation would involve scientific notation
-- (e.g. @0.05@ → @\"5.0e-2\"@).  This exercises the fix for the
-- \"Unexpected character: e\" bug in @serializeValue@ / @parseNumOrRef@.
floatRectPDF :: BS.ByteString
floatRectPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 6 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  -- /Rect uses 0.05 – a value whose show representation is "5.0e-2"
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (FloatField) /V (Hi) /Rect [0.05 0.05 200.05 12.05] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  ]

-- | A minimal PDF with a radio button group (initially unselected: @\/V \/@)
-- and a text field.  The radio group's child widget annotations have no @\/T@
-- key, which is the pattern that caused the original bug.
radioPDF :: BS.ByteString
radioPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 7 0 R 8 0 R 9 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R 9 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  -- Radio group: /V / means empty-name selection (unselected)
  , "<< /FT /Btn /Ff 49152 /T (RadioGroup) /V / /Kids [ 7 0 R 8 0 R ] >>"
  -- Widget annotations without /T (anonymous)
  , "<< /Type /Annot /Subtype /Widget /Parent 6 0 R /Rect [100 700 120 720] /P 3 0 R /AS /Off >>"
  , "<< /Type /Annot /Subtype /Widget /Parent 6 0 R /Rect [150 700 170 720] /P 3 0 R /AS /Off >>"
  -- Text field
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (TextField1) /V (InitVal) /Rect [100 650 400 670] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  ]

-- | A PDF with a radio group in the shape the CRA forms use and pdftk fills
-- them with: the kids' on-state names (@\/0@, @\/1@) differ from the group's
-- @\/Opt@ export values (@(1)@, @(2)@), and a selected group stores the state
-- name in @\/V@.  The arguments are the group's @\/V@ spelling and the kids'
-- @\/AS@ states, so both the blank form (@\/V \/@, kids off) and the
-- pdftk-filled form (@\/V \/0@, first kid on) are constructible.
optRadioPDF :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
optRadioPDF groupV kid1AS kid2AS = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 7 0 R 8 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  , "<< /FT /Btn /Ff 49152 /T (RadioGroup) /Opt [(1) (2)] /V " <> groupV <> " /Kids [ 7 0 R 8 0 R ] >>"
  , "<< /Type /Annot /Subtype /Widget /Parent 6 0 R /Rect [100 700 120 720] /P 3 0 R /AS " <> kid1AS
    <> " /AP << /N << /0 9 0 R >> >> >>"
  , "<< /Type /Annot /Subtype /Widget /Parent 6 0 R /Rect [150 700 170 720] /P 3 0 R /AS " <> kid2AS
    <> " /AP << /N << /1 10 0 R >> >> >>"
  , "<< /Type /XObject /Subtype /Form /BBox [0 0 10 10] /Length 3 >>\nstream\non\nendstream"
  , "<< /Type /XObject /Subtype /Form /BBox [0 0 10 10] /Length 3 >>\nstream\non\nendstream"
  ]

-- | A minimal PDF with an AcroForm that has an empty @\/Fields@ array
-- (i.e. no form fields at all).
noFieldsPDF :: BS.ByteString
noFieldsPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 3 0 R >>"
  , "<< /Type /Pages /Kids [] /Count 0 >>"
  , "<< /Fields [] >>"
  ]

-- | A PDF with a text field and a check box, laid out the way Adobe LiveCycle
-- writes forms: neither field has a @\/V@ until it is filled, so each holds the
-- empty value.  The check box has one \"on\" appearance stream, named @1@,
-- besides @Off@, and is off.  The AcroForm carries XFA packets.
formPDF :: BS.ByteString
formPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 4 0 R 6 0 R ] >>"
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (TextField1) /Rect [100 700 400 720] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  , "<< /Fields [ 4 0 R 6 0 R ] /DR << /Font << /Helv 7 0 R >> >> /DA (/Helv 0 Tf 0 g) /XFA 8 0 R >>"
  , "<< /Type /Annot /Subtype /Widget /FT /Btn /T (CheckBox1) /AS /Off /Rect [100 650 120 670] /P 3 0 R"
    <> " /AP << /N << /1 9 0 R /Off 10 0 R >> >> >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Length 15 >>\nstream\n<xdp>fake</xdp>\nendstream"
  , appearanceStream, appearanceStream
  ]

appearanceStream :: BS.ByteString
appearanceStream = "<< /Type /XObject /Subtype /Form /BBox [0 0 10 10] /Length 8 /Resources << >> >>\nstream\nq Q q Q\nendstream"

-- | A minimal PDF with a signature field — the kind of field meant to be
-- signed by hand or in a signing application, never filled by machine.
sigFieldPDF :: BS.ByteString
sigFieldPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 4 0 R ] >>"
  , "<< /Type /Annot /Subtype /Widget /FT /Sig /T (Signature1) /Rect [100 700 400 720] /P 3 0 R >>"
  , "<< /Fields [ 4 0 R ] >>"
  ]

-- | The document layout of 'makePDF', but with its cross-reference written as
-- a cross-reference /stream/ (PDF 1.5+) instead of a traditional table.
--
-- The stream is left uncompressed (it has no @\/Filter@), which the
-- specification allows.  Its object takes the slot after the last of
-- @contents@.  Whether a document is encrypted makes no difference to how an
-- incremental update is written, so an unencrypted one is enough to exercise
-- that path.
makeXRefStreamPDF :: [BS.ByteString] -> BS.ByteString
makeXRefStreamPDF contents =
  let header    = "%PDF-1.5\n"
      xrefObj   = length contents + 1
      (body, offsets) = foldl' addObj (header, []) (zip [1 ..] contents)
      xrefOff   = BS.length body
      -- one 7-byte row per object slot: type, 4-byte offset, 2-byte generation
      row i | i == 0         = BS.pack (0 : words32 0 ++ [0xFF, 0xFF])        -- object 0 is free
            | i < xrefObj    = BS.pack (1 : words32 (offsets !! (i - 1)) ++ [0, 0])
            | otherwise      = BS.pack (1 : words32 xrefOff ++ [0, 0])        -- the stream itself
      rows      = BS.concat (map row [0 .. xrefObj])
      streamObj = BSC.pack (show xrefObj <> " 0 obj\n<< /Type /XRef /Size " <> show (xrefObj + 1)
                            <> " /Root 1 0 R /W [1 4 2] /Length ")
                    <> BSC.pack (show (BS.length rows)) <> " >>\nstream\n"
                    <> rows <> "\nendstream\nendobj\n"
  in body <> streamObj <> "startxref\n" <> BSC.pack (show xrefOff) <> "\n%%EOF\n"
  where
    addObj (acc, offs) (n, content) =
      let objBS = BSC.pack (show (n :: Int) <> " 0 obj\n") <> content <> "\nendobj\n"
      in (acc <> objBS, offs ++ [BS.length acc])

-- | An offset as a 4-byte big-endian byte string, the second field of a
-- cross-reference stream's @\/W [1 4 2]@ rows.
words32 :: Int -> [Word8]
words32 n = [fromIntegral (n `shiftR` s) | s <- [24, 16, 8, 0]]

-- | An offset in the ten-digit field of a traditional cross-reference entry.
pad10 :: Int -> BS.ByteString
pad10 n = BSC.pack (replicate (10 - length s) '0' <> s)
  where s = show n

-- | A hybrid-reference document (§7.5.8.4): its newest cross-reference section
-- is a traditional table whose trailer also has @\/XRefStm@, pointing at a
-- cross-reference stream.  The two field objects are located only in the
-- stream — the classic table lists them as free — which is how Adobe Acrobat
-- writes such documents for backward compatibility with readers that know
-- only tables.
hybridPDF :: BS.ByteString
hybridPDF =
  let contents =
        [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"                                -- 1
        , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"                                      -- 2
        , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 6 0 R 8 0 R ] >>"  -- 3
        , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"                           -- 4
        , "<< /Fields [ 6 0 R 8 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"                  -- 5
        , widget 700 720 "TextField1" "Hello"                                                -- 6, stream-only
        , widget 650 670 "StreamOnly" "SO"                                                   -- 8, stream-only
        ]
      numbers = [1, 2, 3, 4, 5, 6, 8 :: Int]
      (body, offsets) = foldl' addObj ("%PDF-1.5\n", []) (zip numbers contents)
      offsetOf n = offsets !! (fromJust (n `elemIndex` numbers))
      streamObj  = 7                                            -- the cross-reference stream
      streamOff  = BS.length body
      -- the stream locates exactly the two objects the table marks free
      rows       = BS.concat [BS.pack (1 : words32 (offsetOf n) ++ [0, 0]) | n <- [6, 8]]
      stream     = BSC.pack (show streamObj <> " 0 obj\n<< /Type /XRef /Size 9 /Root 1 0 R /W [1 4 2] /Index [6 1 8 1] /Length ")
                     <> BSC.pack (show (BS.length rows)) <> " >>\nstream\n"
                     <> rows <> "\nendstream\nendobj\n"
      tableOff   = BS.length body + BS.length stream
      entry i | i `elem` [0, 6, 8] = pad10 0 <> " 65535 f\r\n"   -- object 0 and the stream-only objects are free
              | i == streamObj     = pad10 streamOff <> " 00000 n\r\n"
              | otherwise          = pad10 (offsetOf i) <> " 00000 n\r\n"
      table      = "xref\n0 9\n" <> BS.concat (map entry [0 .. 8])
      trailer    = "trailer\n<< /Size 9 /Root 1 0 R /XRefStm " <> BSC.pack (show streamOff)
                    <> " >>\nstartxref\n" <> BSC.pack (show tableOff) <> "\n%%EOF\n"
  in body <> stream <> table <> trailer
  where
    widget top bottom n v = "<< /Type /Annot /Subtype /Widget /FT /Tx /T (" <> n <> ") /V (" <> v
                            <> ") /Rect [100 " <> BSC.pack (show top) <> " 400 " <> BSC.pack (show bottom)
                            <> "] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
    addObj (acc, offs) (n, content) =
      let objBS = BSC.pack (show (n :: Int) <> " 0 obj\n") <> content <> "\nendobj\n"
      in (acc <> objBS, offs ++ [BS.length acc])

-- | Like 'simplePDF', with its cross-reference written as a stream.
xrefStreamPDF :: BS.ByteString
xrefStreamPDF = makeXRefStreamPDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 6 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (TextField1) /V (Hello) /Rect [100 700 400 720] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  ]

-- | A PDF with page content stream text that labels form fields.
-- "First Name:" is drawn near the @FirstName@ field,
-- "Email:" is drawn near the @Email@ field.
labelledPDF :: BS.ByteString
labelledPDF =
  let streamData = "BT\n/Helv 12 Tf\n1 0 0 1 100 750 Tm\n(First Name:) Tj\n1 0 0 1 100 650 Tm\n(Email:) Tj\nET"
      streamObj  = "<< /Length " <> BSC.pack (show (BS.length streamData))
                    <> " >>\nstream\n" <> streamData <> "\nendstream"
  in makePDF
    [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 6 0 R >>"
    , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
    , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Contents 4 0 R /Annots [ 7 0 R 8 0 R ] /Resources << /Font << /Helv 5 0 R >> >> >>"
    , streamObj
    , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
    , "<< /Fields [ 7 0 R 8 0 R ] /DR << /Font << /Helv 5 0 R >> >> >>"
    , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (FirstName) /V () /Rect [100 730 400 745] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
    , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (Email) /V () /Rect [100 630 400 645] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
    ]

-- | Like 'labelledPDF', but the label is drawn with octal escapes, the way
-- generators spell characters outside their output encoding: @(\101\102\61)@,
-- that is @A@, @B@ and @1@.  One escape has three digits, one has two, and two
-- of them are adjacent.
octalLabelPDF :: BS.ByteString
octalLabelPDF =
  let streamData = "BT\n/Helv 12 Tf\n1 0 0 1 100 750 Tm\n(\\101\\102\\61) Tj\nET"
      streamObj  = "<< /Length " <> BSC.pack (show (BS.length streamData))
                    <> " >>\nstream\n" <> streamData <> "\nendstream"
  in makePDF
    [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 6 0 R >>"
    , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
    , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Contents 4 0 R /Annots [ 7 0 R ] /Resources << /Font << /Helv 5 0 R >> >> >>"
    , streamObj
    , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
    , "<< /Fields [ 7 0 R ] /DR << /Font << /Helv 5 0 R >> >> >>"
    , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (Octal) /V () /Rect [100 730 400 745] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
    ]

-- | 'simplePDF' with an @\/Encrypt@ dictionary spliced into its trailer, so
-- that parsing exercises the encryption validation.  The rest of the document
-- is ordinary unencrypted bytes; the point is what the library says when it
-- meets an @\/Encrypt@ dictionary it cannot or can honour.
withEncryptDict :: BS.ByteString -> BS.ByteString
withEncryptDict dict =
  let (before, rest) = BS.breakSubstring "/Root" simplePDF
  in before <> "/Encrypt << " <> dict <> " >> " <> rest

-- | An @\/Encrypt@ dictionary of a revision or cipher this library does not
-- implement must be rejected with a clear \"unsupported\" message.  Before the
-- validation existed, such a document got a key derived the revision-4 way
-- from whatever @\/O@ and @\/P@ happened to hold, and every string decrypted
-- silently to garbage.  A supported dictionary gets past the validation.
testRejectsUnsupportedEncryption :: FailRef -> IO ()
testRejectsUnsupportedEncryption ref = do
  let cases =
        [ ( "/Filter /Standard /V 5 /R 5 /P -1 /O <0055> /U <0055>"
          , "AES-256 encryption (/V 5, /R 5)" )
        , ( "/Filter /Standard /V 2 /R 3 /P -1 /O <0055> /U <0055>"
          , "RC4 encryption (/V 2, /R 3)" )
        , ( "/Filter /Standard /V 4 /R 4 /CF <</StdCF <</CFM /V2>>>> /StmF /StdCF /StrF /StdCF /P -1 /O <0055> /U <0055>"
          , "an RC4 (/CFM /V2) crypt filter" ) ]
  mapM_ (\(dict, why) ->
           case parsePDF (withEncryptDict dict) of
             Right _  -> modifyIORef ref ("a PDF with " <> why <> " should not parse without a password" :)
             Left err -> assertM ref ("a PDF with " <> why <> " should be rejected as unsupported, not with: " <> err)
                           ("Unsupported" `isInfixOf` err))
        cases
  -- The dictionary of the shape the CRA forms carry gets past the validation:
  -- whatever it fails with afterwards (there is no real key material here),
  -- it is not rejected as unsupported.
  let supported = "/Filter /Standard /V 4 /R 4 /CF <</StdCF <</CFM /AESV2 /Length 16>>>> /StmF /StdCF /StrF /StdCF /P -1 /O <0055> /U <0055>"
  case parsePDF (withEncryptDict supported) of
    Right _  -> return ()
    Left err -> assertM ref ("a supported /Encrypt dictionary should pass the validation, but was rejected with: " <> err)
                  (not ("Unsupported" `isInfixOf` err))

-- | Like 'labelledPDF', but the fragments are drawn out of reading order and
-- with padding around their text: on one line, @(world)@ — the right-hand
-- part — is drawn before @(Hello)@, the left-hand part; a lower line follows,
-- padded with spaces.  The label must come out as it is read.
outOfOrderLabelPDF :: BS.ByteString
outOfOrderLabelPDF =
  let streamData = "BT\n/Helv 12 Tf\n1 0 0 1 100 700 Tm\n(world) Tj\n1 0 0 1 60 700 Tm\n(Hello) Tj\n1 0 0 1 60 660 Tm\n(  padded  ) Tj\nET"
      streamObj  = "<< /Length " <> BSC.pack (show (BS.length streamData))
                    <> " >>\nstream\n" <> streamData <> "\nendstream"
  in makePDF
    [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 6 0 R >>"
    , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
    , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Contents 4 0 R /Annots [ 7 0 R ] /Resources << /Font << /Helv 5 0 R >> >> >>"
    , streamObj
    , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
    , "<< /Fields [ 7 0 R ] /DR << /Font << /Helv 5 0 R >> >> >>"
    , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (Order) /V () /Rect [60 690 400 712] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
    ]

-- ---------------------------------------------------------------------------
-- Test runner

type FailRef = IORef [String]

assertM :: FailRef -> String -> Bool -> IO ()
assertM ref msg ok = unless ok $ modifyIORef ref (msg :)

runTest :: FailRef -> String -> IO () -> IO ()
runTest failRef testName action = do
  prevFails <- readIORef failRef
  action
  newFails <- readIORef failRef
  if length newFails == length prevFails
    then putStrLn $ "  PASS  " <> testName
    else do
      let newMsgs = take (length newFails - length prevFails) newFails
      putStrLn $ "  FAIL  " <> testName
      mapM_ (\m -> putStrLn $ "        " <> m) (reverse newMsgs)

-- | Build a minimal FDF value to use as fill input.
makeFillFDF :: Field -> FDF
makeFillFDF f = FDF "1 0 obj\n" f "endobj\ntrailer\n\n<<\n/Root 1 0 R\n>>\n"

-- | Extract the 'FieldContent' from a 'PDF''s form body.
formContent :: PDF -> FieldContent
formContent = content . body . form

-- ---------------------------------------------------------------------------
-- Tests

-- | Parsing simplePDF should produce a single text field with value "Hello".
testParseSimple :: FailRef -> IO ()
testParseSimple ref =
  case parsePDF simplePDF of
    Left err  -> modifyIORef ref (("parsePDF simplePDF: " <> err) :)
    Right pdf -> do
      let fdf = form pdf
      assertM ref "simplePDF: field name should be TextField1" $
        name (body fdf) == "TextField1"
      assertM ref "simplePDF: field value should be Hello" $
        content (body fdf) == FieldValue "Hello"

-- | Parsing radioPDF should produce a radio group field (with /V /)
-- and a text field.
testParseRadio :: FailRef -> IO ()
testParseRadio ref =
  case parsePDF radioPDF of
    Left err  -> modifyIORef ref (("parsePDF radioPDF: " <> err) :)
    Right pdf ->
      case formContent pdf of
        Children kids -> do
          assertM ref ("Expected 2 top-level children, got " <> show (length kids))
                      (length kids == 2)
          case kids of
            [radioField, textField] -> do
              assertM ref "radio group name" (name radioField == "RadioGroup")
              assertM ref "radio group /V /" (content radioField == FieldNameValue "")
              assertM ref "text field name" (name textField == "TextField1")
              assertM ref "text field /V (InitVal)" (content textField == FieldValue "InitVal")
            _ -> return ()
        other ->
          modifyIORef ref (("Expected Children, got: " <> show other) :)

-- | fillPDF should update a text field value and parsePDF on the result
-- should return the new value.
testFillSimple :: FailRef -> IO ()
testFillSimple ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in case parsePDF simplePDF of
       Left err     -> modifyIORef ref (("parsePDF simplePDF: " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF simplePDF: " <> err) :)
           Right filled ->
              assertM ref "filled value should be 'World'" $
                formContent filled == FieldValue "World"

-- | fillPDF on a radio-button PDF should allow updating the text field
-- and the result should round-trip correctly.
testFillRadio :: FailRef -> IO ()
testFillRadio ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "Filled" }
  in case parsePDF radioPDF of
       Left err     -> modifyIORef ref (("parsePDF radioPDF: " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF radioPDF: " <> err) :)
           Right filled ->
              case formContent filled of
                Children kids ->
                  let textFields = filter (\k -> name k == "TextField1") kids
                  in assertM ref "TextField1 should be 'Filled'" $
                       all (\k -> content k == FieldValue "Filled") textFields
                FieldValue v ->
                  assertM ref "single field should be 'Filled'" (v == "Filled")
                other ->
                  modifyIORef ref (("Unexpected body: " <> show other) :)

-- | A signature field is never filled by machine: a fill that targets it
-- writes nothing, and the field keeps the value it had.
testRejectsSignatureFill :: FailRef -> IO ()
testRejectsSignatureFill ref =
  case parsePDF sigFieldPDF of
    Left err -> modifyIORef ref (("parsePDF sigFieldPDF: " <> err) :)
    Right pdf -> do
      let updates = Field { name = "", content = Children
                              [ Field { name = "Signature1", content = FieldValue "forged" } ] }
      case parsePDF sigFieldPDF >>= fillPDF (FDF "1 0 obj\n" updates "endobj\ntrailer\n\n<<\n/Root 1 0 R\n>>\n") of
        Left err -> modifyIORef ref (("fillPDF sigFieldPDF: " <> err) :)
        Right filled -> do
          assertM ref "the signature field's value must be untouched"
            (contentOf "Signature1" filled == contentOf "Signature1" pdf)

-- | An empty /name/ value (@\/V \/@, an unselected radio group) must parse
-- without error (regression for the \"Empty name\" / \"Unexpected character: e\"
-- bug).  'parsePDF' keeps it as a 'FieldNameValue' both before and after a fill,
-- and the empty text is a valid name, so it serialises back as @\/V \/@ — what
-- an unchecked checkbox or radio button in the CRA forms holds.
testEmptyNameRoundTrip :: FailRef -> IO ()
testEmptyNameRoundTrip ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "X" }
      radioOf p = [content k | k <- childrenOf (formContent p), name k == "RadioGroup"]
      textOf p = [content k | k <- childrenOf (formContent p), name k == "TextField1"]
  in case parsePDF radioPDF of
       Left err     -> modifyIORef ref (("parsePDF radioPDF: " <> err) :)
       Right pdf ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF radioPDF: " <> err) :)
           Right filled -> do
             assertM ref "parsePDF: /V / should parse as a FieldNameValue \"\"" (radioOf pdf == [FieldNameValue ""])
             assertM ref "the radio's value should survive the fill as FieldNameValue \"\"" (radioOf filled == [FieldNameValue ""])
             assertM ref "TextField1 should be 'X' after the fill" (textOf filled == [FieldValue "X"])

-- | A radio group whose kids' on-states (@\/0@, @\/1@) differ from the
-- group's @\/Opt@ export values (@(1)@, @(2)@) — the shape of the CRA forms'
-- buttons and of what pdftk writes into them.  Filling by export value stores
-- the state name in @\/V@ and switches the matching kid on; extraction
-- translates the state name back to the export value, which is what keeps the
-- fill idempotent.
testOptRadioGroup :: FailRef -> IO ()
testOptRadioGroup ref = do
  -- a group filled by pdftk (/V /0, first kid on) extracts as the export value
  case parsePDF (optRadioPDF "/0" "/0" "/Off") of
    Left err  -> modifyIORef ref (("parsePDF pre-filled optRadioPDF: " <> err) :)
    Right pdf -> assertM ref "the state name /0 must extract as the export value 1"
                   (formContent pdf == FieldNameValue "1")
  -- the blank group extracts as the empty value
  let blank = optRadioPDF "/" "/Off" "/Off"
      fdf1 = makeFillFDF Field { name = "RadioGroup", content = FieldNameValue "1" }
      fdf2 = makeFillFDF Field { name = "RadioGroup", content = FieldNameValue "2" }
  case parsePDF blank of
    Left err  -> modifyIORef ref (("parsePDF blank optRadioPDF: " <> err) :)
    Right pdf -> assertM ref "the blank group must extract as the empty value"
                   (formContent pdf == FieldNameValue "")
  -- filling with the first export value writes the state name and switches the kid on
  case parsePDF blank of
    Left err  -> modifyIORef ref (("parsePDF blank optRadioPDF: " <> err) :)
    Right pdf ->
      case fillPDF fdf1 pdf of
        Left err     -> modifyIORef ref (("fillPDF optRadioPDF: " <> err) :)
        Right filled -> do
          let update = appendedBy blank filled
          assertM ref "the group must hold the state name /0" (lineStarting "/V " update == Just "/V /0")
          assertM ref "the first kid must be switched on, as /0" ("/AS /0" `BSC.isInfixOf` update)
          assertM ref "the unselected kid must not be rewritten" (not ("/AS /Off" `BSC.isInfixOf` update))
          assertM ref "the filled group must extract as the export value 1"
                     (formContent filled == FieldNameValue "1")
          -- and filling the same value again must not write anything
          case fillPDF fdf1 filled of
            Left err      -> modifyIORef ref (("re-fill optRadioPDF: " <> err) :)
            Right filled2 -> assertM ref "re-filling the same export value must not append anything"
                               (serializePDF filled2 == serializePDF filled)
  -- filling with the second export value selects the other kid
  case parsePDF blank of
    Left err  -> modifyIORef ref (("parsePDF blank optRadioPDF: " <> err) :)
    Right pdf ->
      case fillPDF fdf2 pdf of
        Left err     -> modifyIORef ref (("fillPDF optRadioPDF 2: " <> err) :)
        Right filled -> do
          let update = appendedBy blank filled
          assertM ref "the group must hold the state name /1" (lineStarting "/V " update == Just "/V /1")
          assertM ref "the second kid must be switched on, as /1" ("/AS /1" `BSC.isInfixOf` update)
          assertM ref "the filled group must extract as the export value 2"
                     (formContent filled == FieldNameValue "2")

-- | The children of a 'Children' node, or the empty list for any other content.
childrenOf :: FieldContent -> [Field]
childrenOf (Children kids) = kids
childrenOf _               = []

-- | The top-level fields of a parsed document.
leavesOf :: PDF -> [Field]
leavesOf = childrenOf . formContent

-- | The @\/V@ line with which 'FDF.serialize' emits the given field content,
-- e.g. @"/V ()"@ or @"/V /On"@; 'Nothing' if there is none.
valueLine :: FieldContent -> Maybe String
valueLine c = listToMaybe
  [l | l <- lines (BSC.unpack (FDF.serialize (makeFillFDF Field { name = "T", content = c }))), "/V " `isPrefixOf` l]

-- | Which values are serialised as PDF names (@\/V \/x@) and which as strings
-- (@\/V (x)@).  A text is a valid name when it is empty or all ASCII
-- alphanumeric — the shape of every checkbox and radio-button option, @On@,
-- @Off@, @1@, @2@, and the empty value of an unchecked box; anything else
-- falls back to a string.
testFieldNameValueSerialization :: FailRef -> IO ()
testFieldNameValueSerialization ref = do
  -- A 'FieldValue' is always a string, whatever the text looks like.
  mapM_ (\(v, expected) -> assertM ref ("a FieldValue of " <> show v <> " should serialise as " <> expected)
                                 (valueLine (FieldValue v) == Just expected))
        [("", "/V ()"), ("1", "/V (1)"), ("On", "/V (On)"), ("a-b", "/V (a-b)")]
  -- A 'FieldNameValue' holding a text that is not a valid name falls back to a string.
  mapM_ (\(v, expected) -> assertM ref ("a FieldNameValue of " <> show v <> " should serialise as " <> expected)
                                 (valueLine (FieldNameValue v) == Just expected))
        [("-1", "/V (-1)"), ("a-b", "/V (a-b)"), ("a_b", "/V (a_b)")
        , ("a.b", "/V (a.b)"), ("/On", "/V (/On)"), ("On", "/V /On"), ("Off", "/V /Off")
        , ("a1", "/V /a1"), ("Yes2", "/V /Yes2"), ("", "/V /"), ("1", "/V /1")
        , ("2", "/V /2"), ("5", "/V /5"), ("1st", "/V /1st"), ("2x", "/V /2x")]

-- | How 'FDF.mapWithKey' treats the two kinds of value.  A field holding a
-- string value keeps holding one whatever the new text is.  A field holding a
-- name value keeps holding one as long as the new text is a valid name (empty
-- or ASCII alphanumeric — the shape of checkbox and radio options like @1@,
-- @2@ and @Off@); any other text turns it into a string value.  Keeping the
-- name kind for such texts is what keeps the canadian-income-tax regression
-- goldens (@\/V \/2@, @\/V \/1@, @\/V \/@) intact.
testMapWithKeyValueKind :: FailRef -> IO ()
testMapWithKeyValueKind ref = do
  let mapped from v = content (body (FDF.mapWithKey (\_ _ -> v) (makeFillFDF Field { name = "T", content = from })))
  mapM_ (\(v, expected) -> assertM ref ("mapping a FieldValue to " <> show v <> " should give " <> expected)
                              (valueLine (mapped (FieldValue "x") v) == Just expected))
        [("On", "/V (On)"), ("", "/V ()"), ("1", "/V (1)"), ("a-b", "/V (a-b)")]
  mapM_ (\(v, expected) -> assertM ref ("mapping a FieldNameValue to " <> show v <> " should give " <> expected)
                              (valueLine (mapped (FieldNameValue "On") v) == Just expected))
        [("On", "/V /On"), ("Off", "/V /Off"), ("a1", "/V /a1"), ("", "/V /"), ("1", "/V /1")
        , ("2", "/V /2"), ("a-b", "/V (a-b)")]
  -- and the content kinds follow suit
  assertM ref "mapping a FieldValue to \"On\" must keep a FieldValue" (mapped (FieldValue "x") "On" == FieldValue "On")
  assertM ref "mapping a FieldNameValue to \"\" must keep a FieldNameValue" (mapped (FieldNameValue "On") "" == FieldNameValue "")
  assertM ref "mapping a FieldNameValue to \"1\" must keep a FieldNameValue" (mapped (FieldNameValue "On") "1" == FieldNameValue "1")
  assertM ref "mapping a FieldNameValue to \"2\" must keep a FieldNameValue" (mapped (FieldNameValue "2") "2" == FieldNameValue "2")
  assertM ref "mapping a FieldNameValue to \"On\" must keep a FieldNameValue" (mapped (FieldNameValue "On") "On" == FieldNameValue "On")

-- | 'FDF.mapKeys' renames field paths — what migrates filled forms from
-- last year's field naming to this year's — preserving the value kinds and
-- the document order of the leaves, moving fields between subtrees on the
-- way, and reporting collisions as errors.
testMapKeys :: FailRef -> IO ()
testMapKeys ref = do
  let nestedForm = Field { name = "form1[0]", content = Children
                           [ Field { name = "Page3[0]", content = Children
                                     [ Field { name = "Line11410[0]", content = Children
                                               [Field { name = "Line_11410_Amount[0]", content = FieldValue "123.45" }] }
                                     , Field { name = "CheckBox[0]", content = FieldNameValue "2" } ] }
                           , Field { name = "Page4[0]", content = Children
                                     [ Field { name = "Line10100[0]", content = Children
                                               [Field { name = "Line_10100_Amount[0]", content = FieldValue "" }] } ] } ] }
      fdf = FDF "" nestedForm ""
      paths = FDF.foldMapWithKey (\p _ -> [p])
      values = FDF.foldMapWithKey (\_ v -> [v])
  assertM ref "mapKeys id must be the identity" (FDF.mapKeys id fdf == fdf)
  let f path | path == ["form1[0]", "Page4[0]", "Line10100[0]", "Line_10100_Amount[0]"]
             = ["form1[0]", "Page3[0]", "Line10199[0]", "Line_10199_Amount[0]"]
             | otherwise = path
      moved = FDF.mapKeys f fdf
  assertM ref "mapKeys must preserve the values"
    (values moved == ["123.45", "2", ""])
  assertM ref "mapKeys must move the renamed field into its new subtree, in document order"
    (paths moved == [["form1[0]", "Page3[0]", "Line11410[0]", "Line_11410_Amount[0]"]
                    ,["form1[0]", "Page3[0]", "CheckBox[0]"]
                    ,["form1[0]", "Page3[0]", "Line10199[0]", "Line_10199_Amount[0]"]])
  let dropped = FDF.mapKeys (\path -> if path == ["form1[0]", "Page4[0]", "Line10100[0]", "Line_10100_Amount[0]"]
                                        then []
                                        else path) fdf
  assertM ref "mapKeys must delete the field renamed to an empty path, leaving its emptied subtree"
    (paths dropped == [["form1[0]", "Page3[0]", "Line11410[0]", "Line_11410_Amount[0]"]
                      ,["form1[0]", "Page3[0]", "CheckBox[0]"]])
  collision <- try (evaluate (length (show (FDF.mapKeys (const ["form1[0]", "Same[0]"]) fdf))))
                 :: IO (Either ErrorCall Int)
  assertM ref "mapKeys must reject renaming several fields onto one value path"
    (either (\e -> "several fields renamed" `isInfixOf` show e) (const False) collision)

-- | A fill-and-parse round-trip on a PDF whose field annotation has
-- fractional /Rect coordinates (e.g. 0.05) whose @show@ representation
-- includes an @e@ exponent.  Before the fix this caused
-- \"Unexpected character: e\" when pdf-to-fdf read the filled PDF.
testFloatRectRoundTrip :: FailRef -> IO ()
testFloatRectRoundTrip ref =
  let fdf = makeFillFDF Field { name = "FloatField", content = FieldValue "OK" }
  in case parsePDF floatRectPDF of
       Left err     -> modifyIORef ref (("parsePDF floatRectPDF: " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF floatRectPDF: " <> err) :)
           Right filled ->
              assertM ref "FloatField value should be 'OK'" $
                formContent filled == FieldValue "OK"

-- | A minimal PDF whose text field value contains raw non-ASCII bytes that
-- are NOT valid UTF-8.  Before the fix, the @ByteStringUTF8@-based parser's
-- 'takeCharsWhile1' would stop at these bytes because they have no character
-- representation, causing the parse to fail.
binaryStringPDF :: BS.ByteString
binaryStringPDF = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 6 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  -- /V contains raw bytes 0x80, 0xFE which are invalid UTF-8
  , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (BinField) /V (A\x80\xfeZ) /Rect [100 700 400 720] /P 3 0 R /DA (/Helv 12 Tf 0 g) >>"
  ]

-- | Parsing a PDF whose literal string field contains raw non-ASCII bytes
-- (invalid UTF-8) should succeed.  This is a regression test for the
-- 'takeCharsWhile1' → 'takeWhile1' fix in 'pdfLiteralContent'.
testBinaryStringParse :: FailRef -> IO ()
testBinaryStringParse ref =
  case parsePDF binaryStringPDF of
    Left err  -> modifyIORef ref (("parsePDF binaryStringPDF: " <> err) :)
    Right pdf -> do
      assertM ref "binaryStringPDF: field name should be BinField" $
        name (body $ form pdf) == "BinField"
      assertM ref "binaryStringPDF: field value should contain raw bytes" $
        content (body $ form pdf) == FieldValue "A\x80\xfeZ"

-- | fillPDF should be idempotent: applying the same FDF twice produces the
-- same byte output as applying it once.
testFillIdempotent :: FailRef -> IO ()
testFillIdempotent ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in case parsePDF simplePDF of
       Left err     -> modifyIORef ref (("parsePDF (first): " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF (first): " <> err) :)
           Right filled1 ->
             case fillPDF fdf filled1 of
               Left err      -> modifyIORef ref (("fillPDF (second): " <> err) :)
               Right filled2 ->
                 assertM ref "fillPDF should be idempotent (same bytes on second call)" $
                   serializePDF filled1 == serializePDF filled2

-- | The bytes 'fillPDF' appends to a document, i.e. its incremental update.
appendedBy :: BS.ByteString -> PDF -> BS.ByteString
appendedBy original filled = BS.drop (BS.length original) (serializePDF filled)

-- | The first line of the update that starts with @prefix@.
lineStarting :: BS.ByteString -> BS.ByteString -> Maybe BS.ByteString
lineStarting prefix update = listToMaybe (filter (prefix `BS.isPrefixOf`) (BSC.lines update))

-- | The content of the field of the given name in a filled form, or 'Nothing'
-- if the form has no such field.
contentOf n filled = listToMaybe [content k | k <- childrenOf (formContent filled), name k == n]

-- | Filling a document with the values it already holds must leave it exactly
-- as it is: not one byte appended.
--
-- 'parsePDF' reports a field that has no @\/V@ as holding the empty value, so
-- feeding a document's own form back to 'fillPDF' asks every such field to be
-- set to @\"\"@.  That is not a change.  (A form made with Adobe LiveCycle has
-- no @\/V@ for any field until it is filled.)
testFillUnchangedLeavesBytes :: FailRef -> IO ()
testFillUnchangedLeavesBytes ref =
  case parsePDF formPDF >>= \pdf -> (,) pdf <$> fillPDF (form pdf) pdf of
    Left err        -> modifyIORef ref (("fillPDF with its own form: " <> err) :)
    Right (pdf, again) -> do
      assertM ref "the fixture's fields hold the empty value, as on a LiveCycle form" $
        contentOf "TextField1" pdf == Just (FieldValue "") && contentOf "CheckBox1" pdf == Just (FieldValue "")
      assertM ref "fillPDF with the form's own values must append nothing" $
        serializePDF again == formPDF

-- | An empty value spelled as a UTF-16BE string of just the BOM, the way Adobe
-- LiveCycle writes it, is the empty value: asking for @\"\"@ leaves it alone.
testFillBOMOnlyEmptyUnchanged :: FailRef -> IO ()
testFillBOMOnlyEmptyUnchanged ref =
  let pdf = makePDF
        [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 3 0 R >>"
        , "<< /Type /Pages /Kids [ 5 0 R ] /Count 1 >>"
        , "<< /Fields [ 5 0 R ] >>"
        , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 5 0 R ] >>"
        -- /V is the two-byte string FE FF, written with octal escapes.
        , "<< /Type /Annot /Subtype /Widget /FT /Tx /T (BOM) /V (\\376\\377) /Rect [100 700 400 720] /DA (/Helv 12 Tf 0 g) >>"
        ]
      fdf = makeFillFDF Field { name = "BOM", content = FieldValue "" }
  in case parsePDF pdf of
       Left err     -> modifyIORef ref (("parsePDF BOM PDF: " <> err) :)
       Right parsed ->
         case fillPDF fdf parsed of
           Left err       -> modifyIORef ref (("fillPDF BOM: " <> err) :)
           Right filled   -> assertM ref "an empty value stored as a BOM-only string must not be rewritten" $
                              serializePDF filled == pdf

-- | A change is written, and only the fields that change: here the text field
-- and, along with it, the AcroForm.  The check box, which has no @\/V@ and is
-- asked for the empty value, is not written.
testFillWritesOnlyChangedFields :: FailRef -> IO ()
testFillWritesOnlyChangedFields ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in case parsePDF formPDF of
       Left err     -> modifyIORef ref (("parsePDF formPDF: " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF formPDF: " <> err) :)
           Right filled -> do
             let update = appendedBy formPDF filled
                 -- every object header at the start of a line in the update
                 objects = sort [BSC.take (8 :: Int) l | l <- BSC.lines update, " obj\n" `BSC.isSuffixOf` (l <> "\n")]
             assertM ref "the text field (object 4) is rewritten" ("4 0 obj" `elem` objects)
             assertM ref "with the new value, as a string" (lineStarting "/V " update == Just "/V (World)")
             assertM ref "the AcroForm (object 5) is rewritten along with it" ("5 0 obj" `elem` objects)
             assertM ref "and nothing else is" (objects == ["4 0 obj", "5 0 obj"])
             assertM ref "the filled form holds the new value" (contentOf "TextField1" filled == Just (FieldValue "World"))

-- | A name value is written as a PDF name whatever the field's value was, and
-- a check box's appearance state follows its value so that the box is shown
-- ticked: the new @\/V@ is the name of the widget's own \"on\" appearance.
testFillCheckBox :: FailRef -> IO ()
testFillCheckBox ref =
  let fdf = makeFillFDF Field { name = "CheckBox1", content = FieldNameValue "1" }
  in case parsePDF formPDF of
       Left err     -> modifyIORef ref (("parsePDF formPDF: " <> err) :)
       Right pdf    ->
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF formPDF: " <> err) :)
           Right filled -> do
             let update = appendedBy formPDF filled
             assertM ref "the check box (object 6) is rewritten" ("6 0 obj" `BS.isInfixOf` update)
             assertM ref "the check box's value is the name 1, not the string \"1\"" (lineStarting "/V " update == Just "/V /1")
             assertM ref "the check box's appearance state becomes 1, not Off" (lineStarting "/AS " update == Just "/AS /1")
             assertM ref "the filled form reports the name value" (contentOf "CheckBox1" filled == Just (FieldNameValue "1"))
             assertM ref "the text field is left alone" (not ("/T (TextField1)" `BS.isInfixOf` update))

-- | A value that does not name one of the check box's appearance streams is
-- stored as a name, but is not made the appearance state: there is no
-- appearance to show for it.
testFillCheckBoxUnknownState :: FailRef -> IO ()
testFillCheckBoxUnknownState ref =
  let fdf = makeFillFDF Field { name = "CheckBox1", content = FieldNameValue "2" }
  in case parsePDF formPDF >>= fillPDF fdf of
       Left err      -> modifyIORef ref (("fillPDF formPDF: " <> err) :)
       Right filled -> do
         let update = appendedBy formPDF filled
         assertM ref "the value 2 is stored as a name, not a string" (lineStarting "/V " update == Just "/V /2")
         assertM ref "the appearance state stays Off, 2 being no appearance of this box" (lineStarting "/AS " update == Just "/AS /Off")
         assertM ref "it does not become 2" (lineStarting "/AS " update /= Just "/AS /2")

-- | Along with the fields, a new version of the AcroForm is written that no
-- longer carries the XFA packets, and that does not set @\/NeedAppearances@:
-- viewers synthesize the missing appearance streams anyway, and the flag
-- makes poppler regenerate all the pre-built appearances, which perturbs
-- @pdftotext@ reading order.
testFillRewritesAcroForm :: FailRef -> IO ()
testFillRewritesAcroForm ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in case parsePDF formPDF >>= fillPDF fdf of
       Left err      -> modifyIORef ref (("fillPDF formPDF: " <> err) :)
       Right filled -> do
         let update = appendedBy formPDF filled
             -- The AcroForm is object 5, and it comes first in the update.
             acro = fst (BS.breakSubstring "endobj" update)
         assertM ref "the AcroForm is rewritten, and comes first" (BS.isPrefixOf "5 0 obj\n<<" update)
         assertM ref "it does not ask for appearances to be regenerated" (not ("/NeedAppearances" `BS.isInfixOf` acro))
         assertM ref "it no longer carries /XFA" (not ("/XFA" `BS.isInfixOf` acro))
         assertM ref "it keeps its other entries" (all (`BS.isInfixOf` acro) ["/DR <<", "/Fields [", "/DA "])
         -- The XFA packets are merely left unreferenced; their object stays.
         assertM ref "the XFA object is still in the document" (BS.length (serializePDF filled) > BS.length formPDF)

-- | A field split into a parent dictionary and an anonymous widget kid that
-- carries a pre-built appearance stream — the shape a pdftk fill leaves
-- behind.  Rewriting the value must drop the stale @\/AP@ from the kid, or
-- viewers go on drawing the old digits: pdftotext of a form refilled with
-- @150000.00@ kept showing the @150000@ that the previous fill had baked.
splitFieldWithAP :: BS.ByteString
splitFieldWithAP = makePDF
  [ "<< /Type /Catalog /Pages 2 0 R /AcroForm 5 0 R >>"
  , "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
  , "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> /Annots [ 7 0 R ] >>"
  , "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
  , "<< /Fields [ 6 0 R ] /DR << /Font << /Helv 4 0 R >> >> >>"
  , "<< /FT /Tx /T (SplitField) /V (150000) /DA (/HeBo 8 Tf 0 g) /Kids [ 7 0 R ] >>"
  , "<< /Type /Annot /Subtype /Widget /Parent 6 0 R /Rect [100 700 200 712] /AP << /N 8 0 R >> >>"
  , "<< /Subtype /Form /BBox [0 0 100 12] /Length 21 >>\nstream\nBT (150000) Tj ET\nendstream"
  ]

testFillDropsStaleAppearance :: FailRef -> IO ()
testFillDropsStaleAppearance ref =
  let fdf = makeFillFDF Field { name = "SplitField", content = FieldValue "New" }
  in case parsePDF splitFieldWithAP >>= fillPDF fdf of
       Left err      -> modifyIORef ref (("fillPDF splitFieldWithAP: " <> err) :)
       Right filled -> do
         BS.writeFile "/tmp/zcode-bash-1AmiQG/out7/filled-split.pdf" (serializePDF filled)
         let update = appendedBy splitFieldWithAP filled
         assertM ref "the update carries the new value" (lineStarting "/V " update == Just "/V (New)")
         assertM ref "the stale /AP is dropped everywhere in the update" (not ("/AP" `BS.isInfixOf` update))
         assertM ref "the widget kid is among the rewritten objects" ("7 0 obj" `BS.isInfixOf` update)
         assertM ref "the field reads back with the new value"
                   (formContent filled == FieldValue "New")
         case parsePDF (serializePDF filled) >>= fillPDF fdf of
           Left err      -> modifyIORef ref (("re-fill splitFieldWithAP: " <> err) :)
           Right refilled ->
             assertM ref "the re-fill changes nothing (idempotency)"
                      (BS.length (serializePDF refilled) == BS.length (serializePDF filled))

-- | The incremental update takes the form of the cross-reference section it
-- supersedes: a stream after a stream, a table after a table.
testXRefFormFollowsDocument :: FailRef -> IO ()
testXRefFormFollowsDocument ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in do
    case parsePDF xrefStreamPDF of
      Left err     -> modifyIORef ref (("parsePDF xrefStreamPDF: " <> err) :)
      Right pdf    -> do
        assertM ref "the fixture's cross-reference is a stream" ("/Type /XRef" `BS.isInfixOf` xrefStreamPDF)
        case fillPDF fdf pdf of
          Left err     -> modifyIORef ref (("fillPDF xrefStreamPDF: " <> err) :)
          Right filled -> do
            let update = appendedBy xrefStreamPDF filled
            assertM ref "the update's cross-reference is a stream too" ("/Type /XRef" `BS.isInfixOf` update)
            assertM ref "and not a table" (not ("\nxref\n" `BS.isInfixOf` update))
            -- The fixture's stream is object 7 with /Size 8; the update needs a
            -- slot of its own, the next free one, so its stream is object 8.
            assertM ref "the update's stream takes the next free slot, object 8" ("8 0 obj\n" `BS.isInfixOf` update)
            assertM ref "so /Size grows from 8 to 9" ("/Size 9" `BS.isInfixOf` update)
            -- The rewritten objects, 5 (the AcroForm) and 6 (the field), are one
            -- run of consecutive numbers; the stream itself, 8, is another.
            assertM ref "the stream lists objects 5–6 and itself" ("/Index [5 2 8 1 ]" `BS.isInfixOf` update)
            assertM ref "it points back at the previous section" ("/Prev " `BS.isInfixOf` update)
            assertM ref "the value survives our own reading of the stream" $
              formContent filled == FieldValue "World"
    case parsePDF simplePDF >>= fillPDF fdf of
      Left err    -> modifyIORef ref (("fillPDF simplePDF: " <> err) :)
      Right filled -> do
        let update = appendedBy simplePDF filled
        assertM ref "after a table, the update is a table" ("\nxref\n" `BS.isInfixOf` update && "trailer" `BS.isInfixOf` update)
        assertM ref "and not a stream" (not ("/Type /XRef" `BS.isInfixOf` update))

-- | A document whose cross-reference is a stream can be filled again: each
-- update supersedes the previous section, and the chain stays readable.
testFillXRefStreamTwice :: FailRef -> IO ()
testFillXRefStreamTwice ref =
  let first  = makeFillFDF Field { name = "TextField1", content = FieldValue "Once" }
      second = makeFillFDF Field { name = "TextField1", content = FieldValue "Twice" }
  in case parsePDF xrefStreamPDF >>= fillPDF first >>= fillPDF second of
       Left err    -> modifyIORef ref (("fillPDF twice: " <> err) :)
       Right twice ->
         assertM ref "the second value is the one held" (formContent twice == FieldValue "Twice")

-- | Parsing a PDF with no form fields should succeed with an empty form.
testParseNoFields :: FailRef -> IO ()
testParseNoFields ref =
  case parsePDF noFieldsPDF of
    Left err  -> modifyIORef ref (("parsePDF noFieldsPDF: " <> err) :)
    Right pdf ->
      assertM ref "noFieldsPDF: form body should be Children []" $
        formContent pdf == Children []

-- | Filling a form-less PDF with an empty FDF should succeed and return
-- the same empty form.
testFillNoFields :: FailRef -> IO ()
testFillNoFields ref =
  let emptyFDF = makeFillFDF Field { name = "", content = Children [] }
  in case parsePDF noFieldsPDF of
       Left err  -> modifyIORef ref (("parsePDF noFieldsPDF: " <> err) :)
       Right pdf ->
         case fillPDF emptyFDF pdf of
           Left err    -> modifyIORef ref (("fillPDF noFieldsPDF: " <> err) :)
           Right filled ->
             assertM ref "filled noFieldsPDF: form body should be Children []" $
               formContent filled == Children []

-- | fieldLabels should return a list of Fields mirroring the form hierarchy
-- where leaf values contain nearby page text.
testFieldLabels :: FailRef -> IO ()
testFieldLabels ref =
  case parsePDF labelledPDF of
    Left err  -> modifyIORef ref (("parsePDF labelledPDF: " <> err) :)
    Right pdf ->
      case fieldLabels pdf of
        Left err -> modifyIORef ref (("fieldLabels: " <> err) :)
        Right fields -> do
          let findField n = [f | f <- fields, name f == n]
          case findField "FirstName" of
            [f] -> assertM ref "fieldLabels: FirstName label should be 'First Name:'" $
                     content f == FieldValue "First Name:"
            _   -> modifyIORef ref ("fieldLabels: FirstName field not found" :)
          case findField "Email" of
            [f] -> assertM ref "fieldLabels: Email label should be 'Email:'" $
                     content f == FieldValue "Email:"
            _   -> modifyIORef ref ("fieldLabels: Email field not found" :)

-- | A label drawn with octal escapes decodes to the characters the escapes
-- denote.  Regression for an off-by-one in the escape's consumed length, which
-- re-read the last octal digit as a literal character: @(\101\102)@ came out
-- as @A1B2@ instead of @AB@.
testOctalEscapedLabel :: FailRef -> IO ()
testOctalEscapedLabel ref =
  case parsePDF octalLabelPDF of
    Left err  -> modifyIORef ref (("parsePDF octalLabelPDF: " <> err) :)
    Right pdf ->
      case fieldLabels pdf of
        Left err -> modifyIORef ref (("fieldLabels: " <> err) :)
        Right fields ->
          case [f | f <- fields, name f == "Octal"] of
            [f] -> assertM ref "the octal-escaped label should decode to AB1, without the digits repeated" $
                     content f == FieldValue "AB1"
            _   -> modifyIORef ref ("fieldLabels: Octal field not found" :)

-- | An incremental update to a hybrid-reference document carries @\/XRefStm@
-- into its trailer: the newest trailer describes the same kind of document as
-- the one it supersedes, so readers that start from it alone still find the
-- objects located only in the cross-reference stream.  (Regression: the
-- carried-over trailer entries used to be @/Root /Info /Encrypt /ID@ only.)
testHybridTrailerCarriesXRefStm :: FailRef -> IO ()
testHybridTrailerCarriesXRefStm ref =
  let fdf = makeFillFDF Field { name = "TextField1", content = FieldValue "World" }
  in case parsePDF hybridPDF of
       Left err  -> modifyIORef ref (("parsePDF hybridPDF: " <> err) :)
       Right pdf -> do
         assertM ref "the fixture is hybrid: a table trailer with /XRefStm and free entries" $
           "/XRefStm" `BS.isInfixOf` hybridPDF && " 65535 f" `BS.isInfixOf` hybridPDF
         assertM ref "the reader finds the stream-only fields through /XRefStm" $
           contentOf "TextField1" pdf == Just (FieldValue "Hello") && contentOf "StreamOnly" pdf == Just (FieldValue "SO")
         case fillPDF fdf pdf of
           Left err     -> modifyIORef ref (("fillPDF hybridPDF: " <> err) :)
           Right filled -> do
             let update = appendedBy hybridPDF filled
             assertM ref "the update is a table, as the superseded section was" ("\nxref\n" `BS.isInfixOf` update && "trailer" `BS.isInfixOf` update)
             assertM ref "its trailer carries /XRefStm over" ("/XRefStm" `BS.isInfixOf` update)
             assertM ref "the filled value survives" (contentOf "TextField1" filled == Just (FieldValue "World"))
             assertM ref "the untouched stream-only field survives too" (contentOf "StreamOnly" filled == Just (FieldValue "SO"))

-- | A label assembled from fragments that were drawn out of reading order,
-- and with padding around their text, comes out as it is read: lines from
-- top to bottom, within a line from left to right, and trimmed.  (The
-- fragments used to be concatenated in the order the generator drew them,
-- with their raw spacing: \"world Hello   padded\".)
testLabelReadingOrder :: FailRef -> IO ()
testLabelReadingOrder ref =
  case parsePDF outOfOrderLabelPDF of
    Left err  -> modifyIORef ref (("parsePDF outOfOrderLabelPDF: " <> err) :)
    Right pdf ->
      case fieldLabels pdf of
        Left err -> modifyIORef ref (("fieldLabels: " <> err) :)
        Right fields ->
          case [f | f <- fields, name f == "Order"] of
            [f] -> assertM ref "the label should read \"Hello world padded\": reading order, trimmed" $
                     content f == FieldValue "Hello world padded"
            _   -> modifyIORef ref ("fieldLabels: Order field not found" :)

-- | fieldLabels on a PDF with no form fields should return an empty list.
testFieldLabelsNoFields :: FailRef -> IO ()
testFieldLabelsNoFields ref =
  case parsePDF noFieldsPDF of
    Left err  -> modifyIORef ref (("parsePDF noFieldsPDF: " <> err) :)
    Right pdf ->
      case fieldLabels pdf of
        Left err -> modifyIORef ref (("fieldLabels noFields: " <> err) :)
        Right fields ->
          assertM ref "fieldLabels: empty list for no-field PDF" $
            null fields

-- | FDF round-trip for non-ASCII values containing @)@.  Before the
-- 'escapeRawBytes' fix, @serializeValue@ would produce UTF-16BE bytes
-- containing a bare @0x29@ byte (the `)` encoding), which the parser would
-- mistake for the string terminator, resulting in "Invalid UTF-16BE stream".
testFdfUtf16RoundTrip :: FailRef -> IO ()
testFdfUtf16RoundTrip ref =
  let val = "caf\233 (aide)"  -- non-ASCII é plus parentheses
      fdf = makeFillFDF Field { name = "T", content = FieldValue val }
      fdfBytes = FDF.serialize fdf
  in case FDF.parse fdfBytes of
       Left err ->
         modifyIORef ref (("FDF utf16 round-trip parse failed: " <> err) :)
       Right fdf' ->
         assertM ref "FDF utf16 round-trip: value should survive" $
           content (body fdf') == FieldValue val

-- ---------------------------------------------------------------------------
-- Fixtures from the qpdf test suite
--
-- The documents in test/files/ come from the qpdf project's own test corpus
-- (see test/files/README.md for their provenance).  They cover structures the
-- synthetic fixtures above do not: an AcroForm that is a direct dictionary in
-- the catalog, radio groups whose widget kids must follow the group's value,
-- UTF-16 text values, fields with no /V at all, and encryption revisions this
-- library does not implement.

fixturePath :: FilePath -> FilePath
fixturePath name = "test/files/" <> name

-- | Every @.pdf@ in @test/files/@, sorted: dropping a new document into the
-- directory is all it takes to bring it under the sweeps below.
fixtureFiles :: IO [FilePath]
fixtureFiles =
  sort . filter (".pdf" `isSuffixOf`) <$> System.Directory.listDirectory "test/files"

-- | The fields of a parsed document, paired with the assertions to make
-- about them: the leaf count, and the (field name, content) pairs to check.
assertFixtureParsed :: FailRef -> FilePath -> Int -> [(T.Text, FieldContent)] -> IO ()
assertFixtureParsed ref file nFields expectations =
  assertParsed ref file $ \pdf -> do
    assertM ref (file <> " should expose " <> show nFields <> " fields")
      (length (leavesOf pdf) == nFields)
    mapM_ (\(n, expected) ->
             assertM ref (file <> ": " <> T.unpack n <> " should hold " <> show expected)
               (contentOf n pdf == Just expected))
          expectations

-- | Parse a document from the qpdf corpus and check its leaf count and the
-- contents of the named fields.
assertParsed :: FailRef -> FilePath -> (PDF -> IO ()) -> IO ()
assertParsed ref path checks = do
  bytes <- BS.readFile path
  case parsePDF bytes of
    Left err  -> modifyIORef ref (("parsePDF " <> path <> ": " <> err) :)
    Right pdf -> checks pdf

-- | Every document in test/files/ either parses with this library or is
-- rejected for its unsupported encryption — nothing else.  Adding a new
-- document to the directory brings it under this sweep automatically.
testCorpusFilesParse :: FailRef -> IO ()
testCorpusFilesParse ref = do
  files <- fixtureFiles
  assertM ref "the fixture directory should contain documents" (not (null files))
  forM_ files $ \file -> do
    bytes <- BS.readFile (fixturePath file)
    case parsePDF bytes of
      Right _ -> return ()
      Left err
        | "Unsupported encryption revision" `isInfixOf` err -> return ()
        | otherwise -> modifyIORef ref ((file <> " neither parses nor is a documented rejection: " <> err) :)

-- | Filling every top-level field of a corpus document with a per-field
-- marker and re-reading the result: every marker must come back.  This
-- exercises the emitter (incremental update, value kinds, appearance-state
-- switching) and the reader end to end on real files.
testCorpusFillRoundTrip :: FailRef -> IO ()
testCorpusFillRoundTrip ref = do
  files <- fixtureFiles
  forM_ files $ \file -> do
    bytes <- BS.readFile (fixturePath file)
    case parsePDF bytes of
      Left _  -> return ()  -- rejected for its encryption; covered elsewhere
      Right pdf -> do
        let tops = childrenOf (formContent pdf)
        unless (null tops) $ do
          let refill f = f { content = FieldValue ("filled-" <> name f) }
              updates  = Field { name = "", content = Children (map refill tops) }
          case parsePDF bytes >>= fillPDF (FDF "1 0 obj\n" updates "endobj\ntrailer\n\n<<\n/Root 1 0 R\n>>\n") of
            Left err -> modifyIORef ref ((file <> ": fill round-trip failed: " <> err) :)
            Right filled -> do
              assertM ref (file <> ": filling every field should append something")
                (serializePDF filled /= bytes)
              case parsePDF (serializePDF filled) of
                Left err -> modifyIORef ref ((file <> ": the filled document should parse: " <> err) :)
                Right reparsed -> forM_ tops $ \f ->
                  let marker = T.pack ("filled-" <> T.unpack (name f)) in
                  -- A field either carries its marker (filled), or is one the
                  -- library declines to fill — signature fields — and keeps
                  -- its original value.
                  assertM ref (file <> ": " <> T.unpack (name f)
                               <> " should read back as its marker or keep its original value")
                    (contentOf (name f) reparsed == Just (FieldValue marker)
                     || contentOf (name f) reparsed == contentOf (name f) pdf)

-- | Serialising this library's own extraction of a fixture and parsing it
-- back preserves the extracted values exactly.
testCorpusFdfRoundTrip :: FailRef -> IO ()
testCorpusFdfRoundTrip ref = do
  files <- fixtureFiles
  forM_ files $ \file -> do
    bytes <- BS.readFile (fixturePath file)
    case parsePDF bytes of
      Left _  -> return ()  -- rejected for its encryption; covered elsewhere
      Right pdf ->
        case FDF.parse (FDF.serialize (form pdf)) of
          Left err -> modifyIORef ref ((file <> ": the serialised FDF should parse: " <> err) :)
          Right reparsed ->
            assertM ref (file <> ": the FDF round-trip should preserve the extracted values")
              (leafPairs (body reparsed) == leafPairs (body (form pdf)))

-- | The documents in test/files/ parsed by this library: leaf counts and the
-- values of the named fields.  These documents come from real generators and
-- cover structures the synthetic fixtures do not: a direct AcroForm
-- dictionary, radio groups, UTF-16 text, absent values, shared field and
-- annotation dictionaries.
testQpdfFixturesParse :: FailRef -> IO ()
testQpdfFixturesParse ref = do
  assertFixtureParsed ref (fixturePath "button-set.pdf") 11
    [ ("r1", FieldNameValue "1"), ("r2", FieldNameValue "2")
    , ("checkbox1", FieldNameValue "Off"), ("checkbox2", FieldNameValue "Yes")
    , ("checkbox3", FieldNameValue "Off")
    , ("text", FieldValue ""), ("text2", FieldValue "salad πʬ")
    , ("combolist1", FieldValue ""), ("list1", FieldValue "")
    , ("drop1", FieldValue ""), ("combodrop1", FieldValue "") ]
  assertFixtureParsed ref (fixturePath "field-types.pdf") 11
    [ ("r1", FieldNameValue "1"), ("checkbox2", FieldNameValue "Yes")
    , ("text2", FieldValue "salad πʬ") ]
  assertFixtureParsed ref (fixturePath "form-fields-and-annotations.pdf") 3
    [ ("Text Box 1", FieldValue "Formy field"), ("Text Box 2", FieldValue "Rot-ccw field")
    , ("r1", FieldNameValue "2") ]
  assertFixtureParsed ref (fixturePath "form-no-need-appearances.pdf") 2
    [ ("Text Box 1", FieldValue ""), ("Text Box 2", FieldValue "") ]
  assertFixtureParsed ref (fixturePath "form-filled-by-acrobat.pdf") 7
    [ ("Text Box 1", FieldValue "abc potato"), ("Text Box 2", FieldValue "salad πʬ xyz")
    , ("Check Box 2", FieldNameValue "Yes") ]

-- | An incremental update onto a fixture keeps the untouched fields and
-- holds the written ones, also after a second update.
testQpdfFixtureFill :: FailRef -> IO ()
testQpdfFixtureFill ref = do
  bytes <- BS.readFile (fixturePath "button-set.pdf")
  case parsePDF bytes >>= fillPDF (makeFillFDF Field { name = "r1", content = FieldNameValue "2" }) of
    Left err -> modifyIORef ref (("fillPDF button-set (radio): " <> err) :)
    Right r1Filled ->
      case parsePDF (serializePDF r1Filled)
             >>= fillPDF (makeFillFDF Field { name = "checkbox1", content = FieldNameValue "Yes" }) of
        Left err     -> modifyIORef ref (("fillPDF button-set (check box): " <> err) :)
        Right filled -> do
          assertM ref "r1 should hold the name 2 after two fills" (contentOf "r1" filled == Just (FieldNameValue "2"))
          assertM ref "checkbox1 should hold the name Yes after two fills" (contentOf "checkbox1" filled == Just (FieldNameValue "Yes"))
          assertM ref "checkbox2 should be untouched" (contentOf "checkbox2" filled == Just (FieldNameValue "Yes"))

-- | Documents encrypted with a revision this library does not implement are
-- rejected with the revision named — these are real files from the qpdf
-- corpus, not synthetic ones.
testRejectsQpdfEncrypted :: FailRef -> IO ()
testRejectsQpdfEncrypted ref =
  mapM_ (\(file, expected) -> do
           bytes <- BS.readFile (fixturePath file)
           case parsePDF bytes of
             Right _  -> modifyIORef ref (file <> " should be rejected as unsupported" :)
             Left err -> assertM ref (file <> " should be rejected as unsupported, not with: " <> err)
                           (expected `isInfixOf` err))
    [ ("enc-R2,V1.pdf", "/V 1, /R 2")
    , ("enc-XI-R6,V5,U=view,O=master.pdf", "/V 5, /R 6") ]

#if defined(WITH_QPDF) || defined(WITH_PDFTK)
-- ---------------------------------------------------------------------------
-- External-tool helpers shared by the cross-checks

-- | Write bytes to a temporary file, removing it afterwards.
withTempFile :: BS.ByteString -> (FilePath -> IO a) -> IO a
withTempFile bytes act = do
  dir <- getTemporaryDirectory
  (path, h) <- openBinaryTempFile dir "fdf-test.pdf"
  BS.hPut h bytes
  hClose h
  act path `finally` removeFile path

-- | Run an external tool with the given full argument list, capturing its
-- standard output (with its error output) as /bytes/: the outputs are not
-- always text — pdftk's FDF, for one, starts with a binary marker line.
toolRunBS :: String -> [String] -> IO (ExitCode, BS.ByteString)
toolRunBS prog args = do
  dir <- getTemporaryDirectory
  (outPath, outH) <- openBinaryTempFile dir "fdf-tool-out"
  (_, _, _, ph) <- createProcess
    (proc prog args) { std_out = UseHandle outH, std_err = UseHandle outH }
  code <- waitForProcess ph
  hClose outH
  out <- BS.readFile outPath
  removeFile outPath
  return (code, out)
#endif

#ifdef WITH_QPDF
-- ---------------------------------------------------------------------------
-- qpdf cross-checks
--
-- The qpdf executable (https://qpdf.org), when available, is an independent
-- implementation of PDF reading and writing.  These tests feed it what this
-- library produces and what its fixtures claim to be; they are skipped when
-- no qpdf can be found (the @QPDF@ environment variable overrides the PATH).
-- Built only when the @qpdf@ flag is on, which is its default.

-- | The qpdf executable, if one can be found: the @QPDF@ environment variable
-- overrides, otherwise it is looked up on the @PATH@.
qpdfPath :: IO (Maybe String)
qpdfPath = do
  env <- lookupEnv "QPDF"
  case env of
    Just p  -> return (Just p)
    Nothing -> findExecutable "qpdf"

-- | Run qpdf on a document given as bytes, returning the exit code and the
-- standard output.
qpdfRun :: String -> [String] -> BS.ByteString -> IO (ExitCode, String)
qpdfRun qpdf args bytes = do
  (code, out) <- withTempFile bytes $ \p -> toolRunBS qpdf (args ++ [p])
  return (code, T.unpack (TE.decodeUtf8With lenientDecode out))

-- | A document with one field update applied.
filledWith :: BS.ByteString -> Field -> IO BS.ByteString
filledWith original update =
  case parsePDF original >>= fillPDF (makeFillFDF update) of
    Left err  -> error ("fixture fillPDF failed: " <> err)
    Right pdf -> return (serializePDF pdf)

-- | @qpdf --check@ must accept both our fixtures and what our emitter
-- produces from them: the classic-table fixtures, the cross-reference stream
-- and hybrid fixtures, and incremental updates onto each kind.
testQpdfCheck :: String -> FailRef -> IO ()
testQpdfCheck qpdf ref = do
  classic   <- filledWith simplePDF (Field { name = "TextField1", content = FieldValue "World" })
  streamed  <- filledWith xrefStreamPDF (Field { name = "TextField1", content = FieldValue "World" })
  hybrid    <- filledWith hybridPDF (Field { name = "TextField1", content = FieldValue "World" })
  textAndBox <- do
    w <- filledWith formPDF (Field { name = "TextField1", content = FieldValue "World" })
    filledWith w (Field { name = "CheckBox1", content = FieldNameValue "1" })
  let cases =
        [ ("the classic-table fixture", simplePDF)
        , ("the xref-stream fixture", xrefStreamPDF)
        , ("the hybrid fixture", hybridPDF)
        , ("a filled classic-table document", classic)
        , ("a filled xref-stream document", streamed)
        , ("a filled hybrid document", hybrid)
        , ("a document with a text fill and a checkbox fill", textAndBox) ]
  mapM_ (\(name, bytes) -> do
           (code, out) <- qpdfRun qpdf ["--check"] bytes
           assertM ref (name <> ": qpdf --check should accept it, exit " <> show code <> ", " <> takeWhile (/= '\n') out)
             (code == ExitSuccess))
        cases

-- | qpdf's extraction of a fixture's fields agrees with ours.
testQpdfExtraction :: String -> FailRef -> IO ()
testQpdfExtraction qpdf ref = do
  (code, out) <- qpdfRun qpdf ["--json", "--json-key=acroform"] formPDF
  assertM ref "qpdf --json acroform should succeed" (code == ExitSuccess)
  mapM_ (\expected -> assertM ref ("qpdf should report " <> expected) (expected `isInfixOf` out))
    [ "\"fullname\": \"TextField1\""
    , "\"fullname\": \"CheckBox1\""
    , "\"fieldtype\": \"/Tx\""
    , "\"fieldtype\": \"/Btn\""
    , "\"appearancestate\": \"/Off\"" ]
  -- a field that does hold a value: qpdf must see what we see (qpdf's JSON v2
  -- spells text strings with a "u:" prefix)
  (_, simpleOut) <- qpdfRun qpdf ["--json", "--json-key=acroform"] simplePDF
  mapM_ (\expected -> assertM ref ("qpdf should report " <> expected <> " for the simple fixture")
                       (expected `isInfixOf` simpleOut))
    [ "\"fullname\": \"TextField1\"", "\"value\": \"u:Hello\"" ]

-- | qpdf sees the values our emitter wrote, with the kinds we were asked for:
-- the text value as a string, the check box's value as the name of its on
-- appearance, the widget's state switched, and the AcroForm asking for
-- appearances to be regenerated.
testQpdfFillSemantics :: String -> FailRef -> IO ()
testQpdfFillSemantics qpdf ref = do
  world <- filledWith formPDF (Field { name = "TextField1", content = FieldValue "World" })
  filled <- filledWith world (Field { name = "CheckBox1", content = FieldNameValue "1" })
  (code, out) <- qpdfRun qpdf ["--json", "--json-key=acroform"] filled
  assertM ref "qpdf --json acroform should succeed on the filled document" (code == ExitSuccess)
  mapM_ (\expected -> assertM ref ("qpdf should see " <> expected <> " in the filled document") (expected `isInfixOf` out))
    [ "\"value\": \"u:World\""
    , "\"value\": \"/1\""
    , "\"appearancestate\": \"/1\""
    , "\"needappearances\": true" ]

-- | For every fixture this library parses, pdftk's own generate_fdf
-- extraction agrees with ours: every field pdftk reports must appear here
-- with the same value.  (pdftk may skip fields — e.g. button-set's
-- checkbox1 — so the comparison runs in that direction only.)
testPdftkExtractionAgreesSweep :: String -> FailRef -> IO ()
testPdftkExtractionAgreesSweep pdftk ref = do
  files <- fixtureFiles
  forM_ files $ \file -> do
    bytes <- BS.readFile (fixturePath file)
    case parsePDF bytes of
      Left _  -> return ()  -- rejected for its encryption; covered elsewhere
      Right pdf -> do
        (code, fdfBytes) <- withTempFile bytes $ \p ->
                              toolRunBS pdftk [p, "generate_fdf", "output", "-"]
        assertM ref (file <> ": pdftk generate_fdf should succeed") (code == ExitSuccess)
        case FDF.parse fdfBytes of
          Left err -> modifyIORef ref ((file <> ": pdftk's FDF should parse with this library: " <> err) :)
          Right fdf -> do
            let theirs = leafPairs (body fdf)
                ours   = leafPairs (body (form pdf))
            mapM_ (\(n, v) ->
                     assertM ref (file <> ": pdftk's " <> show n <> " = " <> show v
                                  <> " should match this library's " <> show (lookup n ours))
                       (lookup n ours == Just v))
              theirs

-- | For every fixture this library parses, qpdf's acroform view agrees with
-- ours (the same distinct field names) and qpdf --check accepts the
-- document.
testQpdfCorpusSweep :: String -> FailRef -> IO ()
testQpdfCorpusSweep qpdf ref = do
  files <- fixtureFiles
  forM_ files $ \file -> do
    bytes <- BS.readFile (fixturePath file)
    case parsePDF bytes of
      Left _  -> return ()  -- rejected for its encryption; covered elsewhere
      Right pdf -> do
        (code, checkOut) <- withTempFile bytes $ \p -> toolRunBS qpdf ["--check", p]
        -- ExitFailure 3 means "succeeded with warnings": these documents are
        -- third-party inputs and may carry pre-existing warnings of their own.
        assertM ref (file <> ": qpdf --check should accept it, exit " <> show code
                     <> ", " <> BSC.unpack (BSC.takeWhile (/= '\n') checkOut))
          (code == ExitSuccess || code == ExitFailure 3)
        (_, js) <- withTempFile bytes $ \p -> toolRunBS qpdf ["--json", "--json-key=acroform", p]
        let qnames = sort (nub (jsonStringValues "fullname" (BSC.unpack js)))
            onames = sort (nub (map fst (leafPairs (body (form pdf)))))
        assertM ref (file <> ": qpdf's field names should agree with ours: "
                     <> show (qnames \\ onames) <> " vs " <> show (onames \\ qnames))
          (qnames == onames)

-- | The values of a @\"key\": \"value\"@ member of qpdf's JSON output.
jsonStringValues :: String -> String -> [String]
jsonStringValues key = go
  where
    pat = "\"" ++ key ++ "\": \""
    go s | pat `isPrefixOf` s =
             let rest = drop (length pat) s
                 (v, rest') = break (== '"') rest
             in v : go rest'
    go (c : s) = go s
    go []      = []

-- | qpdf's reading of the copied fixtures agrees with ours: every non-empty
-- value of the named fields appears under its qualified name.
testQpdfFixturesAgree :: String -> FailRef -> IO ()
testQpdfFixturesAgree qpdf ref =
  mapM_ (\(file, pairs) -> do
           bytes <- BS.readFile (fixturePath file)
           (code, out) <- qpdfRun qpdf ["--json", "--json-key=acroform"] bytes
           assertM ref ("qpdf --json acroform should succeed on " <> file) (code == ExitSuccess)
           mapM_ (\(field, value) ->
                    assertM ref (file <> ": qpdf should report " <> field <> " = " <> show value)
                      (("\"fullname\": \"" <> field <> "\"") `isInfixOf` out
                       && ("\"value\": \"" <> value <> "\"") `isInfixOf` out))
                 pairs)
    [ ("button-set.pdf", [("r1", "/1"), ("r2", "/2"), ("checkbox2", "/Yes"), ("text2", "u:salad πʬ") :: (String, String)])
    , ("form-fields-and-annotations.pdf", [("Text Box 1", "u:Formy field"), ("r1", "/2")])
    , ("form-filled-by-acrobat.pdf", [("Text Box 1", "u:abc potato"), ("Text Box 2", "u:salad πʬ xyz"), ("Check Box 2", "/Yes")]) ]

-- | Filling a radio group through the library switches the widgets: qpdf
-- sees the group's new value, the kid whose appearance offers it switched
-- on, the kid that used to be on switched off, and the untouched group's
-- widgets alone.
testQpdfRadioFillSemantics :: String -> FailRef -> IO ()
testQpdfRadioFillSemantics qpdf ref = do
  bytes <- BS.readFile (fixturePath "button-set.pdf")
  case parsePDF bytes >>= fillPDF (makeFillFDF Field { name = "r1", content = FieldNameValue "2" }) of
    Left err -> modifyIORef ref (("fillPDF button-set: " <> err) :)
    Right filled -> do
      (code, out) <- qpdfRun qpdf ["--json", "--json-key=acroform"] (serializePDF filled)
      assertM ref "qpdf --json acroform should succeed on the filled radio group" (code == ExitSuccess)
      let countOf needle = go 0 0
            where
              go n _ | [] == needle = n
              go n i
                | i > length out - length needle = n
                | needle `isPrefixOf` drop i out = go (n + 1) (i + 1)
                | otherwise = go n (i + 1)
      assertM ref "r1's value should be the name /2" ("\"value\": \"/2\"" `isInfixOf` out)
      assertM ref "the kid offering /2 should be switched on (r1's and r2's own)" $
        countOf "\"appearancestate\": \"/2\"" == 2
      assertM ref "the kid that used to be on should be switched off" $
        countOf "\"appearancestate\": \"/1\"" == 0
#endif

#ifdef WITH_PDFTK
-- ---------------------------------------------------------------------------
-- pdftk cross-checks
--
-- pdftk is the tool this library replaced: these tests check that pdftk can
-- extract the fields of the documents this library reads, and fill a form
-- from the FDF this library writes — with this library reading both back.

-- | The pdftk executable, if one can be found: the @PDFTK@ environment
-- variable overrides, otherwise it is looked up on the @PATH@.
pdftkPath :: IO (Maybe String)
pdftkPath = do
  env <- lookupEnv "PDFTK"
  case env of
    Just p  -> return (Just p)
    Nothing -> findExecutable "pdftk"

-- | pdftk's own FDF extraction of a fixture, read back with this library's
-- parser: the field must come through with its name and value.
testPdftkExtractsFields :: String -> FailRef -> IO ()
testPdftkExtractsFields pdftk ref =
  withTempFile simplePDF $ \pdfPath -> do
    (code, fdfBytes) <- toolRunBS pdftk [pdfPath, "generate_fdf", "output", "-"]
    assertM ref ("pdftk generate_fdf should succeed, exit " <> show code)
      (code == ExitSuccess)
    case FDF.parse fdfBytes of
      Left  err -> modifyIORef ref (("pdftk's FDF should parse with this library: " <> err) :)
      Right fdf -> do
        assertM ref "pdftk should extract the field's name" (name (body fdf) == "TextField1")
        assertM ref "pdftk should extract the field's value" (content (body fdf) == FieldValue "Hello")

-- | Every leaf of a parsed form as @(dotted name, value text)@, with
-- nameless wrapper levels skipped.
leafPairs :: Field -> [(String, String)]
leafPairs f = go [] [f]
  where
    go _   [] = []
    go pre (Field { name = n, content = FieldValue v } : more) =
      leaf (pre ++ [n]) v : go pre more
    go pre (Field { name = n, content = FieldNameValue v } : more) =
      leaf (pre ++ [n]) v : go pre more
    go pre (Field { name = n, content = Children ks } : more) =
      go (pre ++ [n]) ks ++ go pre more
    leaf segs v = (T.unpack (T.intercalate "." (filter (not . T.null) segs)), T.unpack v)

testPdftkFillAgrees :: String -> FailRef -> IO ()
testPdftkFillAgrees pdftk ref = do
  bytes <- BS.readFile (fixturePath "button-set.pdf")
  let hierarchical = FDF "1 0 obj\n" (Field { name = "", content = Children
                          [ Field { name = "r1", content = FieldNameValue "2" }
                          , Field { name = "checkbox1", content = FieldNameValue "1" }
                          , Field { name = "text", content = FieldValue "hello world" } ] })
                          "endobj\ntrailer\n\n<<\n/Root 1 0 R\n>>\n"
      -- pdftk's fill_form wants a flat /Fields list; it does not traverse
      -- the nameless root wrapper this library's own FDF uses.
      flat = BSC.pack $ concat
        [ "%FDF-1.2\n1 0 obj\n\n<<\n/FDF \n<<\n/Fields [\n"
        , "<<\n/T (r1)\n/V /2\n>>\n"
        , "<<\n/T (checkbox1)\n/V /1\n>>\n"
        , "<<\n/T (text)\n/V (hello world)\n>>\n"
        , "]\n>>\n>>\nendobj\ntrailer\n\n<<\n/Root 1 0 R\n>>\n%%EOF\n" ]
  case parsePDF bytes >>= fillPDF hierarchical of
    Left err -> modifyIORef ref (("ours fill: " <> err) :)
    Right oursFilled ->
      withTempFile bytes $ \pdfPath ->
        withTempFile flat $ \fdfPath ->
          withTempFile BS.empty $ \outPath -> do
            (code, _) <- toolRunBS pdftk [pdfPath, "fill_form", fdfPath, "output", outPath]
            assertM ref "pdftk fill_form should succeed" (code == ExitSuccess)
            pdftkFilled <- BS.readFile outPath
            case parsePDF pdftkFilled of
              Left err -> modifyIORef ref (("pdftk's filled output should parse: " <> err) :)
              Right p -> do
                assertM ref "this library's fill should hold checkbox1's on-state"
                  (contentOf "checkbox1" oursFilled == Just (FieldNameValue "1"))
                mapM_ (\(n, v) ->
                         assertM ref ("both fills should set " <> T.unpack n <> " = " <> show v)
                           (contentOf n oursFilled == Just v && contentOf n p == Just v))
                  [ ("r1", FieldNameValue "2"), ("text", FieldValue "hello world") ]

-- | pdftk's fill_form consumes the FDF this library writes: the filled
-- document must be one this library can re-read, with the written value.
testPdftkFillsOurFdf :: String -> FailRef -> IO ()
testPdftkFillsOurFdf pdftk ref = do
  let fdfBytes = FDF.serialize (makeFillFDF Field { name = "TextField1", content = FieldValue "World" })
  withTempFile simplePDF $ \pdfPath ->
    withTempFile fdfBytes $ \fdfPath ->
      withTempFile BS.empty $ \outPath -> do
        (code, _) <- toolRunBS pdftk [pdfPath, "fill_form", fdfPath, "output", outPath]
        assertM ref "pdftk fill_form should accept the FDF this library writes"
          (code == ExitSuccess)
        filled <- BS.readFile outPath
        case parsePDF filled of
          Left  err -> modifyIORef ref (("pdftk's filled output should parse: " <> err) :)
          Right p   -> assertM ref "pdftk should have written the value into the field"
                         (formContent p == FieldValue "World")
#endif

-- ---------------------------------------------------------------------------
-- Main

main :: IO ()
main = do
  failRef <- newIORef []
  let run name t = runTest failRef name (t failRef)
  run "parse simple text field PDF"          testParseSimple
  run "parse radio button PDF"               testParseRadio
  run "parse PDF with no form fields"        testParseNoFields
  run "fill form-less PDF with empty FDF"    testFillNoFields
  run "fill simple text field"               testFillSimple
  run "fill radio PDF (text field only)"     testFillRadio
  run "radio /Opt export values round-trip"  testOptRadioGroup
  run "empty-name /V / round-trips"           testEmptyNameRoundTrip
  run "float /Rect coords survive round-trip" testFloatRectRoundTrip
  run "binary bytes in literal string"        testBinaryStringParse
  run "fillPDF is idempotent"                testFillIdempotent
  run "fieldLabels maps text to fields"      testFieldLabels
  run "octal-escaped label decodes"          testOctalEscapedLabel
  run "label fragments in reading order"     testLabelReadingOrder
  run "fieldLabels on no-field PDF"          testFieldLabelsNoFields
  run "FDF UTF-16BE round-trip with parens"  testFdfUtf16RoundTrip
  run "name/string value serialization"      testFieldNameValueSerialization
  run "mapWithKey value kind"                testMapWithKeyValueKind
  run "mapKeys renames field paths"          testMapKeys
  run "unchanged values leave the bytes"     testFillUnchangedLeavesBytes
  run "BOM-only empty value is unchanged"    testFillBOMOnlyEmptyUnchanged
  run "only changed fields are written"      testFillWritesOnlyChangedFields
  run "check box: name value and /AS"        testFillCheckBox
  run "check box: unknown state keeps /AS"   testFillCheckBoxUnknownState
  run "AcroForm rewritten (appearances, XFA)" testFillRewritesAcroForm
  run "fill drops the stale appearance of split fields" testFillDropsStaleAppearance
  run "xref form follows the document"       testXRefFormFollowsDocument
  run "xref-stream document filled twice"    testFillXRefStreamTwice
  run "hybrid trailer carries /XRefStm"      testHybridTrailerCarriesXRefStm
  run "unsupported encryption is rejected"   testRejectsUnsupportedEncryption
  run "signature fields are never filled"    testRejectsSignatureFill
  run "qpdf corpus fixtures parse"           testQpdfFixturesParse
  run "qpdf corpus fixture fill"             testQpdfFixtureFill
  run "qpdf corpus encrypted rejected"       testRejectsQpdfEncrypted
  run "every corpus document parses"         testCorpusFilesParse
  run "corpus fill round-trip"               testCorpusFillRoundTrip
  run "corpus FDF round-trip"                testCorpusFdfRoundTrip
#ifdef WITH_QPDF
  mqpdf <- qpdfPath
  case mqpdf of
    Nothing -> putStrLn "  SKIP  qpdf cross-checks (qpdf executable not found; set QPDF to enable)"
    Just qpdf -> do
      putStrLn ("  (qpdf cross-checks using " <> qpdf <> ")")
      run "qpdf --check accepts our PDFs"        (testQpdfCheck qpdf)
      run "qpdf extraction agrees with parsePDF" (testQpdfExtraction qpdf)
      run "qpdf sees the filled semantics"       (testQpdfFillSemantics qpdf)
      run "qpdf agrees on the corpus fixtures"   (testQpdfFixturesAgree qpdf)
      run "qpdf sees the radio fill semantics"   (testQpdfRadioFillSemantics qpdf)
      run "qpdf corpus sweep (check + names)"    (testQpdfCorpusSweep qpdf)
#endif
#ifdef WITH_PDFTK
  mpdftk <- pdftkPath
  case mpdftk of
    Nothing -> putStrLn "  SKIP  pdftk cross-checks (pdftk executable not found; set PDFTK to enable)"
    Just pdftk -> do
      putStrLn ("  (pdftk cross-checks using " <> pdftk <> ")")
      run "pdftk extracts our fixtures"          (testPdftkExtractsFields pdftk)
      run "pdftk fills the FDF we write"         (testPdftkFillsOurFdf pdftk)
      run "pdftk fill agrees with ours"          (testPdftkFillAgrees pdftk)
      run "pdftk corpus sweep (extraction)"      (testPdftkExtractionAgreesSweep pdftk)
#endif
  failures <- readIORef failRef
  if null failures
    then do
      putStrLn "\nAll tests passed."
      exitSuccess
    else do
      putStrLn $ "\n" <> show (length failures) <> " assertion(s) failed."
      exitFailure

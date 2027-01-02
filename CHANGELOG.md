# Revision history for forms-data-format

## Unreleased

* `fillPDF` writes the incremental update in the form of the cross-reference
  section it supersedes: a cross-reference stream (PDF 1.5+) after a stream,
  a traditional table otherwise.  Ghostscript could not open a document whose
  cross-reference stream was followed by a table.
* `fillPDF` only writes the fields whose value changes, and leaves the file
  untouched when none does.  Previously every field was rewritten on every
  fill, because the values were compared as raw bytes although the same text
  has many spellings (an absent `/V`, a UTF-16BE BOM-only string, …).
* `fillPDF` writes a name value as a PDF name and a string value as a string,
  instead of always following the type of the value already stored, and it
  sets a check box's `/AS` appearance state along with its `/V` so that the
  box is shown ticked.
* `fillPDF` also rewrites the AcroForm dictionary without `/XFA`, so that
  viewers do not prefer the stale XFA data over the written values.  It no
  longer sets `/NeedAppearances`: viewers synthesize the appearance streams
  of fields that lack them anyway, and the flag made poppler regenerate all
  the pre-built appearances — shifting their glyphs slightly, which reordered
  the reading-order output of `pdftotext`.  To keep the drawn glyphs in step
  with the new values without the flag, `fillPDF` drops the `/AP` entry of
  every text or choice field it rewrites, along with its widget kids': a
  pre-built appearance shows the digits of the value it was built for, and
  pdftotext of a form refilled with `150000.00` kept showing the `150000`
  that an earlier fill had baked.
* The incremental update's trailer carries `/XRefStm` over from the previous
  one, so a hybrid-reference document (§7.5.8.4) stays hybrid and readers
  that start from the newest trailer alone still find the objects located
  only in its cross-reference stream.
* The `/Encrypt` dictionary is validated before a key is derived: an
  unsupported revision (`/V 5` with `/R 5`, AES-256, or `/V 2` with `/R 3`,
  RC4) or an unsupported crypt filter is now rejected with an explicit
  message instead of being decrypted with a revision-4 key, which silently
  produced garbage.
* `fieldLabels` assembles a field's label from its text fragments in reading
  order — lines from top to bottom, within a line from left to right — and
  trims the fragments, instead of concatenating them in the order the
  content stream happened to draw them, with their raw spacing.
* The catalog's `/AcroForm` entry may be a direct dictionary as well as an
  indirect reference; a direct one used to fail the parse with "/AcroForm is
  not a reference" and is now rewritten as a new object on fill.
* `fillPDF` switches the appearance state of every widget of a button field
  to follow the field's new value, descending into radio groups whose
  widgets sit below sub-groups, instead of only touching the object the
  update lands on.  Signature fields (`/FT /Sig`) are never filled: their
  `/V` holds the signature, applied by hand or in a signing application.
* An indirect `/V` that points at a stream object — PDFBox and Acrobat
  store large text-field values that way — is resolved wherever a field's
  value is read: `parsePDF` reports the stream's contents as the field
  value (instead of the empty string), and `fillPDF` compares against them,
  so that filling such a field with the value it already holds writes
  nothing.
* `Text.FDF.parse` accepts several sibling fields in `/Fields`, the shape
  pdftk's `generate_fdf` writes for some documents, wrapping them in a
  nameless root field; single-root documents parse as before.
* Added `mapKeys` and `mapFieldKeys` to rename the field paths of an FDF —
  e.g. to migrate filled forms from one form version to another.
* A radio group whose kids' on-state names differ from their export values —
  `/Opt [(1) (2)]` with states `/0` and `/1`, as in the CRA T1 forms — is now
  read and filled through the `/Opt` mapping, the way pdftk does: `parsePDF`
  reports the selected kid's export value instead of the raw appearance state
  (`/V /0` reads as `1`), and `fillPDF` stores the matching kid's state name
  in `/V` and switches that kid on.
* The test suite gained documents from the qpdf and Apache PDFBox projects'
  own test corpora (`test/files/`, see the README there for their
  provenance) and, behind the new `qpdf` and `pdftk` flags (both on by
  default; the solver may turn them off, and `-f-qpdf` / `-f-pdftk` exclude
  the checks outright), cross-checks of `qpdf --check` and qpdf's own field
  extraction against this library's, and of pdftk's field extraction and
  `fill_form` against the FDF this library writes — all skipped at run time
  when the executable in question is not found.  The pdftk checks assert
  equality of results: pdftk's field extraction of the corpus documents
  matches this library's, and filling the same updates through pdftk and
  through this library produces the same field values.

## 0.4 -- 2026-03-18

* Added module `Text.FDF.PDF` with `parsePDF` and `fillPDF` functions for
  converting between PDF AcroForm fields and FDF format, removing the need
  for the external `pdftk` tool
* Added executables `pdf-to-fdf` and `fdf-to-pdf`
* Added `cabal.project` to allow building with GHC 9.6+ (relaxes overly
  strict upper bounds on `base` in transitive dependencies)

## 0.1 -- 2023-04-03

* First version. Released on an unsuspecting world.

## 0.2 -- 2023-04-09

* Removed an extra newline from reserialization.

## 0.2.0.1 -- 2023-11-25

* Bumped the upper bound of the `bytestring` dependency.

## 0.2.1 -- 2024-02-29

* Properly parse and serialize special and Unicode characters

## 0.3 -- 2025-02-15

* Changed the `Field` data type, as it appears to never have a value and children at the same time
* Added executables `fdfdiff` and `fdfpatch`

# Test fixtures

The `.pdf` files in this directory are copied from the test suite of the
[qpdf](https://github.com/qpdf/qpdf) project (directory `qpdf/qtest/qpdf`),
commit tree of version 12.4.4 (2025), where the same files serve as fixtures
for qpdf's interactive-form and encryption tests:

* `button-set.pdf`, `field-types.pdf` — one page with every kind of form
  field (text, radio groups, check boxes, combo boxes, lists, drop-downs).
  The catalog carries the AcroForm as a *direct* dictionary.
* `form-fields-and-annotations.pdf` — a form whose field dictionaries are
  shared with their widget annotations.
* `form-no-need-appearances.pdf` — a form whose fields have no `/V` at all.
* `form-filled-by-acrobat.pdf` — the same form filled in by Adobe Acrobat,
  with text (including non-ASCII UTF-16 strings), radio and check-box values.
* `enc-R2,V1.pdf` — encrypted with the revision 2 handler (RC4, 40 bit).
* `enc-XI-R6,V5,U=view,O=master.pdf` — encrypted with the revision 6 handler
  (AES-256), user password `view`.

They are Copyright © 2005–2025 Jay Berkenbilt, Manish Sahani and
contributors to the qpdf project, and are distributed under the Artistic
License 2.0 (`https://opensource.org/license/artistic-2-0`), under which
qpdf is itself licensed.  They are redistributed here, unmodified, as test
input; everything else in this repository is BSD-3-Clause.

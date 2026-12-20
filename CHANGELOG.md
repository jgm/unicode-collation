# Changelog

`unicode-collation` uses [PVP Versioning](https://pvp.haskell.org).

## Unreleased

  * Update to Unicode 16.0.0 (#21).  `data/allkeys.txt`,
    `data/UnicodeData.txt`, and the UCA conformance tests are now
    version 16.0.0, and the hard-coded implicit weight ranges are
    updated accordingly (CJK Extensions H and I are added, several
    CJK ranges are extended, and the Tangut Supplement range is
    shortened).  Note that sort keys change for most strings.

  * Remap tailorings to DUCET 16.0.0 weights.  The tailorings are
    derived from the Perl module Unicode::Collate, which is based on
    DUCET 13.0.0.  The new script `scripts/remap-tailoring.py`
    translates their weights into DUCET 16.0.0 weight space, and the
    Makefile's `tailorings` target now uses it.  A few orderings
    change because DUCET 16.0.0 itself changed the weights of some
    characters (e.g. R ROTUNDA is now a secondary variant of r).

  * Fix parsing of collation elements with four weights.  Elements
    with an explicit fourth weight were treated as completely
    ignorable.  This affected the ja and ko tailorings, and made
    most of the ja tailoring ineffective (e.g. ア and イ compared
    equal).

  * Use explicit level 4 weights with non-ignorable and blanked
    variable weighting, as Unicode::Collate does.  The ja tailoring
    uses these to put hiragana before katakana when they are
    otherwise equal, so with the default settings
    `collate "ja" "あ" "ア"` is now `LT` rather than `EQ`.  Use
    `ja-u-ka-shifted` to get the old behavior.  Sort keys for
    collations without explicit level 4 weights (all but ja and ko)
    are unaffected.

  * ja: order kanji by JIS X 0208, as Unicode::Collate does.
    JIS X 0208 kanji now sort first, in JIS order, followed by
    other kanji in code point order.  The data for this was
    already included but was not being used.

  * Cache tailored collations.  `collatorFor` used to merge the
    tailoring into the DUCET table on every call (several ms for
    ja or zh); the merged tables are now computed once per process.

  * Speed up normalization.  Code points with no canonical
    decomposition and a zero combining class (almost all of them)
    are now detected with a fast bitmap check, rather than map
    lookups.  This makes `sortKey` about 20-30% faster on CJK and
    Hangul text and text with combining marks.

  * Store sort keys in a packed representation.  `SortKey` is now
    a newtype over a `ShortByteString` of big-endian 16-bit weights,
    so sort keys take much less memory and are compared with a byte
    comparison.  `SortKey` remains available as a (bidirectional)
    pattern synonym, so existing code that constructs or matches on
    `SortKey [Word16]` keeps working; `sortKeyWeights` is a new
    function returning the weights.  `sortKey` builds keys directly
    into a buffer, 15-30% faster than before, and `sortOn (sortKey c)`
    on 200,000 strings uses 58-77% less memory.  `collate` still
    compares lazily constructed weights, so it stops at the first
    difference.  Note that, since packed keys are always computed in
    full, `sortOn (sortKey c)` can be slower than before on inputs
    where almost all strings differ in their first characters.

  * Test suite: only compare `toNFD` with unicode-transforms on code
    points assigned in our Unicode data, and require
    unicode-transforms >= 0.4 and unicode-data >= 0.7 (Unicode 16.0.0)
    (#21).

  * Guard `foldl'` import under CPP.

  * Remove stack.yaml and the `tested-with` stanza.

## 0.1.3.7

  * Docs: recommend `sortOn (sortKey c)` over `sortBy (collate c)`.
    `collate` recomputes the sort key of each argument on every
    comparison, whereas `sortOn` computes each key only once.  Update
    the headline example and guidance accordingly.

  * Replace IntSet lookups with range checks in implicit weight calculation.
    `calculateImplicitWeight` previously tested CJK/ideograph
    membership using large IntSets defined in its where-clause.
    Since the data is essentially contiguous ranges, replace the
    IntSets with simple range-comparison predicates. This removes
    is ~25% faster on CJK-heavy sorting at -O1. Also drop a
    duplicate range, remove the now-unused Data.IntSet import,
    and correct a misleading (harmless, due to Word16 truncation)
    0x7FFFF mask to 0x7FFF in the fallback case.

  * Test: guard implicit-weight ideograph ranges against data drift.
    The CJK/Tangut/Nushu/Khitan ranges in Text.Collate.Collation are
    hand-coded and decoupled from the shipped Unicode data.  Add a test
    that enumerates every code point the data marks as an ideograph
    (from the @implicitweights directives in allkeys.txt and the CJK
    Ideograph First/Last markers in UnicodeData.txt) and asserts each
    receives an ideographic implicit primary weight (< 0xFBC0) rather
    than the generic unassigned bucket.  A future data bump that does
    not update the ranges will now fail, naming the uncovered points.

  * Benchmarks: force full sorts with `nf` instead of `whnf`.
    `whnf` only evaluated the result list to its first cons cell, so the
    benchmarks measured finding the minimum rather than a full sort. Using
    `nf` forces the entire sorted list, giving a representative measurement.

  * Add `bench-sortkey` benchmark comparing `collate` with `sortKey`.
    This self-contained benchmark (no text-icu/QuickCheck deps) measures
    `sortBy (collate c)` against `sortOn (sortKey c)` across several input
    shapes, demonstrating the speedup from computing each sort key once.

  * Add an `icu-benchmark` flag (default off) guarding the existing
    text-icu benchmark, so the new benchmark can be built without the ICU
    C library.

  * Add a CJK-focused benchmark exercising the implicit weight path.

  * Add flake.nix.

  * CI: Support GHC 9.10 (David Binder), 9.12 (Austin Ziegler), and
    9.14 (Li-yao Xia).

  * Add cabal.project.

## 0.1.3.6

  * Update to build with GHC 9.8 (Laurent P. René de Cotret).

## 0.1.3.5

  * Allow text 2.1.

## 0.1.3.4

  * Allow base 4.18.

## 0.1.3.3

  * Allow base 4.17.  Closes #12.

## 0.1.3.2

  * Allow text 2.0.

## 0.1.3.1

  * Allow base 4.16 (so the library can compile with ghc 9.2).

  * Micro-optimization in normalize; update benchmarks.

## 0.1.3

* Add `collateWithUnpacker` (#4).  This allows the library to be
  used with types other than Text.  Alternatively we could use a
  typeclass such as mono-traversable, but this seems a lighter-weight
  solution and keeps dependencies down.

* Add Text.Collate.Normalize, exporting `toNFD`.  By doing our
  own normalization, we avoid a dependency on unicode-transforms,
  and we gain the ability to do normalization incrementally (lazily).
  This is useful because in practice, the ordering of two
  strings is very often decided on the basis of one or two
  initial characters; normalizing the whole string is thus a
  waste of time.

* Improve benchmark suite, with more varied samples.

* Remove dependency on bytestring-lexing; use Data.Text.Read
  instead.

* Add internal module Text.Collate.UnicodeData.
  This generates unicode data from `data/UnicodeData.txt`.
  Remove `data/DerivedCombiningClass.txt`, which is no longer
  needed. to get canonical combining class data.

* Remove dependency on filepath.

* Fix getCollationElements behaviour with discontiguous matches
  (Christian Despres, #5).  The getCollationElements function
  now implements a more or less exact translation of section
  S2.1 of the main UCA algorithm. Since DUCET does not satisfy
  well-formedness condition 5, that function cannot rearrange
  the unblocked non-starters as it was doing previously.  We now
  pass all conformance tests.

* Unit test: skip conformance tests that yield invalid code
  points, as allowed by the spec (#6).  "Implementations that do
  not weight surrogate code points the same way as reserved code
  points may filter out such lines lines in the test cases,
  before testing for conformance." Uncomment the commented-out
  lines in the collation tests.

* Rename internal CombiningClass module -> CanonicalCombiningClass.

* Generalize `matchLongestPrefix` to `Foldable`.
  Rewrite using `foldM` for clarity.

* Rewrite `recursivelyDecompose` using a fold.


## 0.1.2

* API change: Expose `collatorOptions` and `CollatorOptions`.
  Deprecate `collatorLang` which is now redundant.

* API change: Export `renderSortKey`.  This renders the sort key in a compact
  form, used by the CLDR collation tests.  A vertical bar is used in place
  of 0000.

* Remove `optCollation` from `CollatorOptions`.  Make the `Collation`
  a separate parameter of `Collator` instead.  This doesn't affect
  the public API but it makes more sense conceptually.

* Avoid spurious FFFFs in sort keys.  We were including FFFFs at L4
  of sort keys even with NonIgnorable, which is not right, though
  it should not affect the sort.

* Move `VariableWeighting` from `Collation` to `Collator` module.

* Add a benchmark for texts of length 1.

* Small optimization: don't generate sort key when strings are equal.

* Executable: add `--hex` and `--verbose` options.  For testing purposes
  it is convenient to enter code points manually as hex numbers.
  `--verbose` causes diagnostic output to be printed to stderr,
  including the tailoring used, options, and normalized code points
  and sort keys.

## 0.1.1

* API change: Add `collatorLang`, which reports the `Lang` used for
  tailoring (which may be different from the `Lang` passed to
  `collatorFor`, because of fallbacks).

* Fix fallback behavior with `lookupLang` (#3).  Previously `lookupLang`
  would let `de` fall back to `de-u-co-phonebk`.

* Add `--verbose` option to executable. This prints the fallback
  Lang used for tailoring to stderr to help diagnose issues.

## 0.1

* Initial release.


# Revision history for streamly-flatparse

## 0.1.1.0 -- unreleased

* Variants of each function for flatparse's `ParserIO` (`parseBreakIO`,
  `parseIO`, `parseBreakOnIO`, `parseManyIO`, `parseArrayIO`), in any
  `MonadIO`, and for `ParserST` (the same names ending in `ST`), in `ST`.
  `parseBreak` and `parseMany` run the parser again at each array, its
  effects with it.

## 0.1.0.0 -- 2026-11-28

* First release on Hackage.
* `parseBreak`, `parse`, `parseBreakOn`, `parseMany` and `parseArray`:
  flatparse parsers on streams of byte arrays, within a size.

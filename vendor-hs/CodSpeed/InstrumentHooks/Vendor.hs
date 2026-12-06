{- | Marker module for the component that compiles the vendored CodSpeed C library.

Cabal has no way to scope @cc-options@ to a single file, so the vendored
@core.c@ lives in its own private sublibrary and this module exists only to give
that sublibrary something to expose. The Haskell bindings are in
"CodSpeed.Instrument.Raw".
-}
module CodSpeed.InstrumentHooks.Vendor (
  instrumentHooksCommit,
) where

{- | The upstream commit the vendored sources were taken from.

Kept in sync with @vendor\/instrument-hooks\/COMMIT@ by
@scripts\/update-instrument-hooks.sh@.

>>> length instrumentHooksCommit
40
-}
instrumentHooksCommit :: String
instrumentHooksCommit = "b8a85ec76ec832541cf0379a391d4014e63b1253"

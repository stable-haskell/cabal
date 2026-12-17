The `mhs-compat-shims` package
==========================

See the [Cabal web site] for more information.

The `mhs-compat-shims` package provides lightweight pure-Haskell and
POSIX C compatibility shims used when building `Cabal`,
`cabal-install-solver`, and `cabal-install` with MicroHs (mhs).

It collects the `Data.Binary`, `Text.PrettyPrint`, `Network.URI`, and
text-encoding shims, tar and gzip adapters, a platform SHA256 binding,
types for rejecting secure repositories, and the
`Distribution.Compat` MHS helpers (`MhsInstances`, `MhsPosix`,
`MhsProcess`), the `Distribution.Client.Compat.Base16` shim, and the
small C helpers in `cbits/` (`mhs_posix`, `mhs_spawn`, `mhs_handle`,
`mhs_sha256`).

Building Cabal with these shims requires a MicroHs compiler with real
`Generic` derivation, the corresponding base-library updates, and the stage1
`ghc-compat` overlay. The tar and gzip adapters use the system programs.
When bootstrapping locally, set `MHS_COMMIT` to a MicroHs revision with
those changes and `MHS_GHC_COMPAT_SRC` to the overlay source if it is
not already installed.

More information
================

Please see the [Cabal web site] for the [user guide] and [API
documentation]. There is additional information available on the
[development wiki].

[user guide]:        http://www.haskell.org/cabal/users-guide
[API documentation]: http://www.haskell.org/cabal/release/cabal-latest/doc/API/Cabal/Distribution-Simple.html
[development wiki]:  https://github.com/haskell/cabal/wiki

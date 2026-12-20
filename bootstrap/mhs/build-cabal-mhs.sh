#!/usr/bin/env bash
# Bootstrap cabal-install (exe:cabal) using MicroHs (mhs 0.17.3.0).
#
# Usage:
#   bootstrap/mhs/build-cabal-mhs.sh [toolchain|build|test|all]
#
# Environment variables:
#   MHS_COMMIT     MicroHs revision with real Generic derivation and the Wave 3 base changes
#   MHS_GHC_COMPAT_SRC  Source directory for the stage1 ghc-compat overlay (optional if installed)
#   MHS_PREFIX     Installation directory for MicroHs + packages (default: $HOME/.mcabal)
#   MHS_SRC_DIR    Checkout directory for stable-haskell/MicroHs (default: _build/mhs-src)
#   ALEX          Alex executable (default: alex on PATH)
#   MHS_CACHE_DIR  Directory for staged .mhscache checkpoints (default: _build/mhs-cache)
#   ARTIFACT_DIR   Output directory for the linked cabal binary (default: _build/artifacts)

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$REPO_ROOT"

MHS_COMMIT="${MHS_COMMIT:-4be0a3cd}"
MHS_VERSION="0.17.3.0"
MHS_PREFIX="${MHS_PREFIX:-$HOME/.mcabal}"
MHS_SRC_DIR="${MHS_SRC_DIR:-$REPO_ROOT/_build/mhs-src}"
MHS_CACHE_DIR="${MHS_CACHE_DIR:-$REPO_ROOT/_build/mhs-cache}"
MHS_AUTOGEN_DIR="${MHS_AUTOGEN_DIR:-$REPO_ROOT/_build/mhs-autogen}"
MHS_WORK_DIR="${MHS_WORK_DIR:-$REPO_ROOT/_build/mhs-work}"
ARTIFACT_DIR="${ARTIFACT_DIR:-$REPO_ROOT/_build/artifacts}"

MHS_BIN="$MHS_PREFIX/bin/mhs"
MCABAL_BIN="$MHS_PREFIX/bin/mcabal"
MHS_PKG_DIR="$MHS_PREFIX/mhs-$MHS_VERSION/packages"
TOOLCHAIN_STAMP="$MHS_PKG_DIR/.cabal-mhs-toolchain-${MHS_COMMIT}.stamp"

export PATH="$MHS_PREFIX/bin:/usr/bin:/bin:$HOME/.mcabal/bin:$PATH"

# Content hash of this script plus the compat patches applied below.
# Stored in $TOOLCHAIN_STAMP so a restore-keys partial cache hit with
# changed inputs automatically rebuilds base and ghc-compat.
toolchain_hash() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$REPO_ROOT/bootstrap/mhs/build-cabal-mhs.sh" \
      "$REPO_ROOT/bootstrap/mhs/base-compat.patch" \
      "$REPO_ROOT/bootstrap/mhs/ghc-compat.patch" | cut -d' ' -f1
  else
    shasum -a 256 "$REPO_ROOT/bootstrap/mhs/build-cabal-mhs.sh" \
      "$REPO_ROOT/bootstrap/mhs/base-compat.patch" \
      "$REPO_ROOT/bootstrap/mhs/ghc-compat.patch" | cut -d' ' -f1
  fi
}

build_toolchain() {
  local toolchain_want toolchain_have toolchain_rebuilt=0
  toolchain_want="$(toolchain_hash)"
  if [ -f "$TOOLCHAIN_STAMP" ]; then
    toolchain_have="$(cat "$TOOLCHAIN_STAMP")"
  fi
  if [ -x "$MHS_BIN" ] && [ "$toolchain_want" = "${toolchain_have:-}" ]; then
    echo "=== [toolchain] Reusing cached MicroHs $MHS_VERSION toolchain in $MHS_PREFIX ==="
    "$MHS_BIN" --version
  else
    echo "=== [toolchain] Building MicroHs $MHS_VERSION ($MHS_COMMIT) ==="
    # Clear any pre-existing package registry from a partial cache restore
    # so stale .pkg files built against an older base are never reused.
    rm -rf "$MHS_PREFIX/mhs-$MHS_VERSION" "$MHS_SRC_DIR"
    mkdir -p "$(dirname "$MHS_SRC_DIR")"
    git clone https://github.com/stable-haskell/MicroHs.git "$MHS_SRC_DIR"
    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"
    # NOTE: stable-haskell/MicroHs already includes all former microhs-full.patch
    # fixes (derRead nullary, solveMany EUVar, uncompressed saveCache,
    # dsApplicativeDo, System.IO.Internal), so no patch is applied here.

    # 1. Build and install stage-0 mhs, cpphs, mcabal, runtime, and base from upstream C sources
    make -C "$MHS_SRC_DIR" MCABAL="$MHS_PREFIX" install

    # 2. Self-compile the MicroHs compiler (src/*/*.hs) into C using stage-0 bin/mhs.
    # Stage-0 bin/mhs (built from upstream C) does not yet support TypeFamilies in
    # our patched lib/GHC/Generics.hs, so shadow only GHC.Generics with the upstream
    # base commit while keeping -ilib for patched lib/System/Directory.hs etc.
    echo "=== [toolchain] Self-compiling MicroHs.Main ==="
    (
      cd "$MHS_SRC_DIR"
      stage0_shim="$MHS_WORK_DIR/stage0-shim"
      rm -rf "$stage0_shim"
      mkdir -p "$stage0_shim/GHC"
      git show b8f17c8b:lib/GHC/Generics.hs > "$stage0_shim/GHC/Generics.hs"
      MHSDIR=. ./bin/mhs -z -i -imhs -isrc -i"$stage0_shim" -ilib -ilib/libmhs MicroHs.Main -ogenerated/mhs-patched.c
      cc -Wall -O3 -DHEAP_CELLS=350000000 -DSTACK_SIZE=32000000 \
        -Isrc/runtime -Isrc/runtime/unix \
        src/runtime/main.c src/runtime/eval.c generated/mhs-patched.c \
        -lm -o "$MHS_BIN"
    )
    "$MHS_BIN" --version

    # 3. Rebuild base-0.17.3.0.pkg uncompressed with self-compiled mhs.
    # Upstream MicroHs lib/ lacks the System.Directory and
    # Data.ByteString.hGetSome APIs cabal-install needs, so patch them in.
    echo "=== [toolchain] Building uncompressed base-$MHS_VERSION.pkg ==="
    (
      git -C "$MHS_SRC_DIR" apply --directory=lib --check "$REPO_ROOT/bootstrap/mhs/base-compat.patch"
      git -C "$MHS_SRC_DIR" apply --directory=lib "$REPO_ROOT/bootstrap/mhs/base-compat.patch"
      grep -q openBinaryTempFileWithDefaultPermissions "$MHS_SRC_DIR/lib/System/IO.hs"
      cd "$MHS_SRC_DIR/lib"
      # Minimal FTP split: keep the list/monad implementations in .Internal
      # modules and turn Data.List / Control.Monad into thin re-export
      # wrappers over Data.Foldable / Data.Traversable (mirroring
      # bootstrap/mhs/pkg-overlay/base in ghc-stage1-mhs). The Prelude.hs
      # FTP hunk and base.cabal entries come from base-compat.patch above.
      # This makes the generalized Foldable/Traversable `length`, `mapM`,
      # ... the canonical ones and fixes `ambiguous value` errors.
      cp Control/Monad.hs Control/Monad/Internal.hs
      cp Data/List.hs Data/List/Internal.hs
      sed -i.bak 's/^module Control\.Monad(/module Control.Monad.Internal(/' Control/Monad/Internal.hs
      sed -i.bak 's/^module Data\.List(/module Data.List.Internal(/' Data/List/Internal.hs
      rm -f Control/Monad/Internal.hs.bak Data/List/Internal.hs.bak
      while IFS= read -r -d '' f; do
        grep -q 'import qualified Prelude()' "$f" || continue
        sed -i.bak \
          -e 's/^\(import[[:space:]].*\)Control\.Monad\([^.[:alnum:]_]\)/\1Control.Monad.Internal\2/g' \
          -e 's/^\(import[[:space:]].*\)Control\.Monad$/\1Control.Monad.Internal/g' \
          -e 's/^\(import[[:space:]].*\)Data\.List\([^.[:alnum:]_]\)/\1Data.List.Internal\2/g' \
          -e 's/^\(import[[:space:]].*\)Data\.List$/\1Data.List.Internal/g' \
          -e 's/^\([[:space:]]*module[[:space:]][[:space:]]*\)Control\.Monad\([^.[:alnum:]_]\)/\1Control.Monad.Internal\2/g' \
          -e 's/^\([[:space:]]*module[[:space:]][[:space:]]*\)Data\.List\([^.[:alnum:]_]\)/\1Data.List.Internal\2/g' \
          -e 's/Data\.List\.\([^A-Z]\)/Data.List.Internal.\1/g' \
          "$f"
        rm -f "$f.bak"
      done < <(find . -name '*.hs' \
        -not -path './Prelude.hs' \
        -not -path './Control/Monad.hs' \
        -not -path './Data/List.hs' \
        -print0)
      cat > Control/Monad.hs <<'EOF'
module Control.Monad
  ( module Control.Monad.Internal
  , mapM, mapM_, forM, forM_, sequence, sequence_, msum
  , zipWithM, zipWithM_, foldM, foldM_, (<$!>)
  ) where

import qualified Prelude ()
import Control.Applicative (Applicative)
import Control.Monad.Internal hiding
  (mapM, mapM_, forM, forM_, sequence, sequence_, msum,
   zipWithM, zipWithM_, foldM, foldM_)
import Data.Foldable
  (Foldable, foldlM, forM_, mapM_, msum, sequence_, sequenceA_)
import Data.Function (($!))
import Data.List.Internal (zipWith)
import Data.Traversable (forM, mapM, sequence, sequenceA)

foldM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM = foldlM

foldM_ :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ f z xs = void (foldlM f z xs)

zipWithM :: Applicative f => (a -> b -> f c) -> [a] -> [b] -> f [c]
zipWithM f xs ys = sequenceA (zipWith f xs ys)

zipWithM_ :: Applicative f => (a -> b -> f c) -> [a] -> [b] -> f ()
zipWithM_ f xs ys = sequenceA_ (zipWith f xs ys)

infixl 4 <$!>

(<$!>) :: Monad m => (a -> b) -> m a -> m b
f <$!> action = action >>= \x -> return $! f x
EOF
      cat > Data/List.hs <<'EOF'
-- Foldable and Traversable operations share their definitions with Prelude.
module Data.List
  ( module Data.List.Internal
  , null, length, foldl, foldl', foldl1, foldr, foldr', foldr1, and, or, any, all, sum, product, concat, concatMap, maximum, minimum, elem, notElem, find, maximumBy, minimumBy
  , mapAccumL, mapAccumR
  ) where

import qualified Prelude ()
import Data.List.Internal hiding (null, length, foldl, foldl', foldl1, foldr, foldr', foldr1, and, or, any, all, sum, product, concat, concatMap, maximum, minimum, elem, notElem, find, maximumBy, minimumBy, mapAccumL, mapAccumR)
import Data.Foldable (null, length, foldl, foldl', foldl1, foldr, foldr', foldr1, and, or, any, all, sum, product, concat, concatMap, maximum, minimum, elem, notElem, find, maximumBy, minimumBy)
import Data.Traversable (mapAccumL, mapAccumR)
EOF
      rm -f "$MHS_PKG_DIR/base-$MHS_VERSION.pkg"
      MHSDIR="$MHS_SRC_DIR" CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" install
    )

    # 4. Fetch Stackage snapshot and install standard pure-Haskell dependencies via mcabal
    echo "=== [toolchain] Installing standard dependencies via mcabal ==="
    mkdir -p "$MHS_WORK_DIR"
    (
      cd "$MHS_WORK_DIR"
      CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" update
      for pkg in containers parsec filepath time async random; do
        echo "--- Installing $pkg ---"
        CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" -r install "$pkg"
      done
    )
    printf '%s\n' "$toolchain_want" > "$TOOLCHAIN_STAMP"
    toolchain_rebuilt=1
  fi

  mkdir -p "$MHS_WORK_DIR"

  # The stage1 overlay provides Cabal's GHC-specific compatibility modules.
  if [ -n "${MHS_GHC_COMPAT_SRC:-}" ]; then
    (
      local overlay_build
      overlay_build="$(mktemp -d "$MHS_WORK_DIR/ghc-compat.XXXXXX")"
      trap 'rm -rf "$overlay_build"' EXIT
      cp -R "$MHS_GHC_COMPAT_SRC/." "$overlay_build/"
      cd "$overlay_build"
      CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" install
    )
  elif [ "$toolchain_rebuilt" = 1 ] || ! compgen -G "$MHS_PKG_DIR/ghc-compat-*.pkg" >/dev/null; then
    # Standalone CI: upstream ghc-compat lacks fingerprintData etc., so fetch
    # the tarball and patch in the APIs cabal-install needs (no extra deps).
    echo "=== [toolchain] Fetching and patching ghc-compat-0.5.11.0 ==="
    (
      local ghc_compat_build
      CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" fetch ghc-compat
      ghc_compat_build="$(mktemp -d "$MHS_WORK_DIR/ghc-compat.XXXXXX")"
      trap 'rm -rf "$ghc_compat_build"' EXIT
      tar -xzf "$MHS_PREFIX/packages/ghc-compat-0.5.11.0.tar.gz" -C "$ghc_compat_build"
      cd "$ghc_compat_build/ghc-compat-0.5.11.0"
      export GIT_CEILING_DIRECTORIES="$ghc_compat_build"
      git apply --check "$REPO_ROOT/bootstrap/mhs/ghc-compat.patch"
      git apply "$REPO_ROOT/bootstrap/mhs/ghc-compat.patch"
      CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" install
    )
  fi

  # 5. Build and install mhs-compat-shims-0.1.0.0.pkg from mhs-compat-shims/
  echo "=== [toolchain] Building and installing mhs-compat-shims-0.1.0.0.pkg ==="
  local mhs_dir="$MHS_PREFIX/mhs-$MHS_VERSION"
  rm -f "$MHS_PKG_DIR"/pretty-mhs-*.pkg \
        "$MHS_PKG_DIR"/uri-mhs-*.pkg \
        "$MHS_PKG_DIR"/binary-mhs-*.pkg \
        "$MHS_PKG_DIR"/text-encoding-mhs-*.pkg
  "$MHS_BIN" +RTS -H600M -K64M -RTS -Pmhs-compat-shims-0.1.0.0 \
    -i"$REPO_ROOT/mhs-compat-shims/src" \
    -I"$REPO_ROOT/mhs-compat-shims/cbits" \
    Codec.Archive.Tar Codec.Archive.Tar.Entry Codec.Archive.Tar.Index \
    Codec.Compression.GZip Crypto.Hash.SHA256 \
    Hackage.Security.Client Hackage.Security.Util.Checked Hackage.Security.Util.Path Hackage.Security.Util.Some \
    Data.Binary Data.Binary.Get Data.Binary.Put \
    Text.PrettyPrint Text.PrettyPrint.HughesPJ Text.EditDistance \
    Network.URI \
    Control.Exception.Safe Data.ByteString.Base16 System.Semaphore \
    GHC.Clock GHC.Environment GHC.IO.Encoding GHC.ResponseFile GHC.Stack \
    Data.Text.Encoding Data.Text.Encoding.Error Data.Text.Internal.Encoding.Utf8 Data.Text.Lazy.Encoding \
    Distribution.Compat.MhsInstances \
    Distribution.Compat.Internal.MhsPosix \
    Distribution.Compat.Internal.MhsProcess \
    Distribution.Client.Compat.Base16 \
    -o "$MHS_WORK_DIR/mhs-compat-shims-0.1.0.0.pkg"
  "$MHS_BIN" -Q "$MHS_WORK_DIR/mhs-compat-shims-0.1.0.0.pkg" "$mhs_dir"

  ls -lh "$MHS_PKG_DIR"/*.pkg
}

write_paths_module() {
  local module="$1"
  cat > "$MHS_AUTOGEN_DIR/$module.hs" <<EOF
module $module (version, getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir) where
import Data.Version (Version(..))
version :: Version
version = Version [3,19,0,0] []
getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir :: IO FilePath
getBinDir = return "$MHS_PREFIX/bin"
getLibDir = return "$MHS_PREFIX/lib"
getDynLibDir = return "$MHS_PREFIX/lib"
getDataDir = return "$MHS_PREFIX/data"
getLibexecDir = return "$MHS_PREFIX/libexec"
getSysconfDir = return "$MHS_PREFIX/etc"
EOF
}

generate_autogen() {
  mkdir -p "$MHS_AUTOGEN_DIR"
  write_paths_module Paths_Cabal
  write_paths_module Paths_cabal_install
}

build_cabal_mhs() {
  generate_autogen
  mkdir -p "$MHS_CACHE_DIR" "$MHS_WORK_DIR" "$ARTIFACT_DIR"

  local active_cache="$MHS_CACHE_DIR/active.mhscache"
  local last_good="$MHS_CACHE_DIR/last-good.mhscache"
  local lexer="$MHS_AUTOGEN_DIR/Distribution/Fields/Lexer.hs"
  mkdir -p "$(dirname "$lexer")"
  (
    local generated
    generated="$(mktemp "${lexer}.XXXXXX")"
    trap 'rm -f "$generated"' EXIT
    "${ALEX:-alex}" -o "$generated" Cabal-syntax/src/Distribution/Fields/Lexer.x
    if ! cmp -s "$generated" "$lexer"; then
      rm -f "$active_cache" "$last_good" "$MHS_CACHE_DIR"/stage*.done
      mv "$generated" "$lexer"
    fi
  )

  local common_flags=(
    -iCabal-syntax/src -iCabal/src -ihooks-exe/cli -ihooks-exe/src
    -icabal-install-solver/src -icabal-install-solver/src-assertion
    -icabal-install/src -icabal-install/main
    "-i$MHS_AUTOGEN_DIR"
    -ICabal-syntax/src -ICabal/src -Icabal-install/src
    -Imhs-compat-shims/cbits
    -DBOOTSTRAPPED_CABAL=1
  )

  local flags=(-v "-C$active_cache" "${common_flags[@]}")
  local flags_ro=(-v "-CR$active_cache" "${common_flags[@]}")

  step_mhs() {
    local name="$1"
    local mod="$2"
    local done_stamp="$MHS_CACHE_DIR/${name}.done"
    if [ -f "$done_stamp" ] && [ -s "$last_good" ]; then
      echo "=== [$name] Reusing completed checkpoint ($mod) ==="
      return 0
    fi
    echo "=== [$name] Compiling $mod ($(date '+%H:%M:%S')) ==="
    if [ -s "$last_good" ]; then
      cp "$last_good" "$active_cache"
    else
      rm -f "$active_cache"
    fi
    "$MHS_BIN" +RTS -H600M -K64M -RTS "${flags[@]}" -c -o "$MHS_WORK_DIR/${name}.c" "$mod"
    if [ -s "$active_cache" ]; then
      mv "$active_cache" "$last_good"
      touch "$done_stamp"
      rm -f "$MHS_WORK_DIR/${name}.c"
      ls -lh "$last_good"
    else
      echo "ERROR: cache empty after $name ($mod)"
      exit 1
    fi
  }

  # Stage 1: Cabal-syntax (127 modules)
  step_mhs stage1             Distribution.PackageDescription.Parsec

  # Stage 2: Cabal + hooks-exe (167 modules)
  step_mhs stage2a            Distribution.Simple.Configure
  step_mhs stage2c            Distribution.Simple
  step_mhs stage2d            Distribution.Simple.SetupHooks.HooksMain

  # Stage 3: cabal-install-solver (53 modules)
  step_mhs stage3             Distribution.Solver.Modular

  # Stage 4: cabal-install (181 modules)
  step_mhs stage4_ciflags     Distribution.Client.CmdInstall.ClientInstallFlags
  step_mhs stage4_pflags      Distribution.Client.ProjectFlags
  step_mhs stage4_pkghash     Distribution.Client.PackageHash
  step_mhs stage4_inlib       Distribution.Client.InLibrary
  step_mhs stage4_spol        Distribution.Client.ProjectPlanning.SetupPolicy
  step_mhs stage4_pplan       Distribution.Client.ProjectPlanning
  step_mhs stage4_cmain       Distribution.Client.Main

  echo "=== [link] Linking $ARTIFACT_DIR/cabal ($(date '+%H:%M:%S')) ==="
  if [ ! -s "$active_cache" ] && [ -s "$last_good" ]; then
    cp "$last_good" "$active_cache"
  fi

  local link_opts=(-optl -lz)
  if [ "$(uname -s)" = "Darwin" ]; then
    link_opts+=(-optl -Wl,-stack_size,0x10000000)
  else
    link_opts+=(-optl -lcrypto)
  fi

  "$MHS_BIN" +RTS -H600M -K64M -RTS "${flags_ro[@]}" \
    mhs-compat-shims/cbits/mhs_posix.c \
    mhs-compat-shims/cbits/mhs_spawn.c \
    mhs-compat-shims/cbits/mhs_handle.c \
    mhs-compat-shims/cbits/mhs_sha256.c \
    "${link_opts[@]}" \
    -o "$ARTIFACT_DIR/cabal" \
    Main

  rm -f "$active_cache"
  ls -lh "$ARTIFACT_DIR/cabal"
}

run_smoke_tests() {
  local cabal_bin="$ARTIFACT_DIR/cabal"
  echo "=== [test] Smoke-testing $cabal_bin ==="
  "$cabal_bin" --version
  "$cabal_bin" --numeric-version
  "$cabal_bin" build --help | grep -E "build-compiler|with-compiler"
  (cd "$REPO_ROOT/Cabal-syntax" && "$cabal_bin" check)

  echo "=== [test] Compiling and running Cabal/tests/ProcessCaptureTests.hs with mhs ==="
  mkdir -p "$MHS_WORK_DIR"
  local active_cache="$MHS_CACHE_DIR/active.mhscache"
  local last_good="$MHS_CACHE_DIR/last-good.mhscache"
  if [ -s "$last_good" ]; then
    cp "$last_good" "$active_cache"
  fi
  "$MHS_BIN" +RTS -H600M -K64M -RTS \
    "-CR$active_cache" \
    -iCabal-syntax/src -iCabal/src -iCabal/tests "-i$MHS_AUTOGEN_DIR" \
    -ICabal-syntax/src -ICabal/src -Imhs-compat-shims/cbits \
    mhs-compat-shims/cbits/mhs_posix.c \
    mhs-compat-shims/cbits/mhs_spawn.c \
    mhs-compat-shims/cbits/mhs_handle.c \
    -o "$MHS_WORK_DIR/ProcessCaptureTests" \
    Cabal/tests/ProcessCaptureTests.hs
  rm -f "$active_cache"
  "$MHS_WORK_DIR/ProcessCaptureTests"
}

cmd="${1:-all}"
case "$cmd" in
  toolchain)
    build_toolchain
    ;;
  build)
    build_cabal_mhs
    ;;
  test)
    run_smoke_tests
    ;;
  all)
    build_toolchain
    build_cabal_mhs
    run_smoke_tests
    ;;
  *)
    echo "Usage: $0 [toolchain|build|test|all]" >&2
    exit 1
    ;;
esac

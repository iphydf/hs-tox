# GHC 9.14's Haskell packages with ours.
{ pkgs ? import ./pkgs.nix }:
(pkgs.haskell.packages.ghc9142.override {
  # We don't use the docs and profiling libraries of packages. Haddock also hangs
  # sometimes. Hatter's packages have the same settings.
  packageSetConfig = _: super: {
    mkDerivation = args: super.mkDerivation ({ doHaddock = false; enableLibraryProfiling = false; } // args);
  };
}).extend (import ./packages.nix pkgs)

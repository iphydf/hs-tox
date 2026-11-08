# GHC 9.14's Haskell packages with ours.
{ pkgs ? import ./pkgs.nix }:
pkgs.haskell.packages.ghc914.extend (import ./packages.nix pkgs)

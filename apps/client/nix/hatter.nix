# Hatter and nixpkgs pins for builds and tests. Local patches are kept in the
# workspace checkout until they're merged.
let
  src = builtins.path {
    name = "hatter";
    path = ../../../../third_party/hatter;
    filter = path: _: baseNameOf path != ".git" && baseNameOf path != "dist-newstyle"
      && baseNameOf path != "node_modules"
      && path != toString terminal && path != toString browser && path != toString desktop;
  };
  # Platform subdirectories, excluded from src above.
  terminal = ../../../../third_party/hatter/terminal;
  desktop = ../../../../third_party/hatter/desktop;
  # Uses host npm packages; only listed here to exclude it from src.
  browser = ../../../../third_party/hatter/browser;
  sources = import "${src}/npins";
in
{
  inherit src sources terminal desktop;
  pkgs = import sources.nixpkgs { };
  app = pkgs: pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [
      ../htox.cabal
      ../cbits
      ../src
      ../test
    ];
  };
}

# Pin Hatter and nixpkgs for builds and tests. Local patches stay in the
# workspace clone until merged.
let
  src = builtins.path {
    name = "hatter";
    path = ../../../../third_party/hatter;
    filter = path: _: baseNameOf path != ".git" && baseNameOf path != "dist-newstyle"
      && baseNameOf path != "node_modules"
      && path != toString terminal && path != toString browser && path != toString desktop;
  };
  # Terminal platform for running hTox on desktop.
  terminal = ../../../../third_party/hatter/terminal;
  # Desktop platform for the desktop app.
  desktop = ../../../../third_party/hatter/desktop;
  # Browser platform using host npm packages.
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
      ../src
      ../test
    ];
  };
}

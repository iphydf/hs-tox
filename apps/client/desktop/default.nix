# Build desktop hTox with `nix-build desktop` and run `result/bin/htox`. Build
# dependencies are exposed via passthru for shell.nix.
let
  hatter = import ../nix/hatter.nix;
  inherit (hatter) pkgs;
  inherit (pkgs.haskell.lib) dontCheck dontHaddock disableLibraryProfiling;
  # Same overrides as the libraries in packages.nix.
  plainly = p: disableLibraryProfiling (dontHaddock (dontCheck p));
  host = pkgs.callPackage "${hatter.desktop}/host.nix" { include = "${hatter.src}/include"; };
  # Desktop sources plus shared icon assets from Android resources.
  src = pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [ ./htox-desktop.cabal ./Main.hs ../platform/res/drawable ];
  };
  hpkgs = (import "${hatter.src}/nix/hpkgs.nix" { inherit pkgs; }).extend
    (pkgs.lib.composeExtensions (import ../../../nix/packages.nix pkgs) (self: super: {
      direct-sqlite = import ../nix/sqlcipher.nix { inherit pkgs; inherit (pkgs) openssl; link = true; } super.direct-sqlite;
      # Don't wrap this with Qt, because it's a library (the final executable
      # gets wrapped below). We also only propagate known pkg-config modules
      # (same as in Hatter's hpkgs.nix).
      hatter-desktop = (pkgs.haskell.lib.overrideCabal
        (plainly (self.callCabal2nix "hatter-desktop" (pkgs.lib.cleanSourceWith { src = hatter.desktop; filter = path: _: baseNameOf path != "dist-newstyle"; }) { hatter-qt-host = host; }))
        { __onlyPropagateKnownPkgConfigModules = true; })
        .overrideAttrs { dontWrapQtApps = true; };
      htox = import ../nix/version.nix pkgs [ hatter.src hatter.desktop ]
        (plainly (self.callCabal2nix "htox" (hatter.app pkgs) { }));
      htox-desktop = pkgs.haskell.lib.overrideCabal
        (self.callCabal2nix "htox-desktop" (pkgs.lib.fileset.toSource { root = ./.; fileset = ./htox-desktop.cabal; }) { })
        (_: { inherit src; postUnpack = "sourceRoot+=/desktop"; });
    }));
  qt = pkgs.qt6;
in
(pkgs.haskell.lib.justStaticExecutables hpkgs.htox-desktop).overrideAttrs (old: {
  # Wrap the executable so it can find the Qt plugins and QML modules.
  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ qt.wrapQtAppsHook ];
  buildInputs = (old.buildInputs or [ ]) ++ [ qt.qtbase qt.qtdeclarative qt.qtmultimedia qt.qtsvg ];
  passthru = (old.passthru or { }) // { inherit pkgs hpkgs host qt; };
})

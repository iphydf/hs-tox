# Desktop shell for `nix-shell --run 'cabal run htox'`. Cabal also builds the
# Hatter Qt platform from source.
let
  inherit (import ./.) pkgs hpkgs host qt;
in
hpkgs.shellFor {
  packages = ps: [ ps.htox-desktop ps.hatter-desktop ];
  nativeBuildInputs = [
    pkgs.cabal-install
    pkgs.pkg-config
    # X server and tools for running hTox and inspecting it (e.g. screenshots).
    pkgs.xorg-server
    pkgs.xdotool
    pkgs.imagemagick
  ];
  QT_PLUGIN_PATH = "${qt.qtbase}/${qt.qtbase.qtPluginPrefix}:${qt.qtmultimedia}/${qt.qtbase.qtPluginPrefix}";
  QML_IMPORT_PATH = "${qt.qtdeclarative}/${qt.qtbase.qtQmlPrefix}:${qt.qtmultimedia}/${qt.qtbase.qtQmlPrefix}";
  FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts pkgs.noto-fonts-color-emoji ]; };
  # Cabal caches pkg-config output for hatter-desktop, so we need to reconfigure
  # whenever the host build changes. Similarly, Nix reuses the same unit ID for
  # htox when its source changes, so we force a relink when that happens.
  #
  # The Qt closure also duplicates a lot of compiler flags, and gcc passes them
  # to the linker in a single 128 KiB environment variable. We deduplicate them
  # here. Each flag is kept together with its argument (first occurrence wins).
  shellHook = ''
    dedupe() {
      printf '%s\n' $1 | awk '
        /^-(isystem|idirafter|rpath)$/ && !flag { flag = $0; next }
        { if (flag) { $0 = flag " " $0; flag = "" }
          if (!seen[$0]++) out = out (out == "" ? "" : " ") $0 }
        END { print out }'
    }
    export NIX_CFLAGS_COMPILE="$(dedupe "$NIX_CFLAGS_COMPILE")" NIX_LDFLAGS="$(dedupe "$NIX_LDFLAGS")"
    unset -f dedupe
    if [ "$(cat dist-newstyle/hatter-qt-host 2>/dev/null)" != ${host} ]; then
      rm -rf dist-newstyle/build/*/*/hatter-desktop-*
      mkdir -p dist-newstyle && echo ${host} > dist-newstyle/hatter-qt-host
    fi
    if [ "$(cat dist-newstyle/htox 2>/dev/null)" != ${hpkgs.htox} ]; then
      rm -rf dist-newstyle/build/*/*/htox-desktop-*
      mkdir -p dist-newstyle && echo ${hpkgs.htox} > dist-newstyle/htox
    fi
  '';
}

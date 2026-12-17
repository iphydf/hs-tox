# Haskell packages nixpkgs has broken, too old or missing: hs-toxcore,
# hs-toxsync, hs-tox, hs-toxav and the msgpack packages from the workspace
# checkouts, and qrcode-core without version bounds.
pkgs: self: super:
let
  inherit (pkgs.lib) fileset;
  inherit (pkgs.haskell.lib) doJailbreak markUnbroken overrideCabal;

  # Only the library (tools and tests need things we don't, and some can't
  # be built for Android).
  libraryWith = args: name: dir: overrideCabal
    (self.callCabal2nix name
      (fileset.toSource {
        root = dir;
        fileset = fileset.unions [
          (dir + "/${name}.cabal")
          (dir + "/LICENSE")
          (dir + "/src")
          (fileset.maybeMissing (dir + "/cbits"))
          (fileset.maybeMissing (dir + "/native"))
        ];
      })
      args)
    (old: {
      postPatch = (old.postPatch or "") + ''
        sed -i '/^\(executable\|test-suite\|benchmark\) /,$d' ${name}.cabal
      '';
      executableHaskellDepends = [ ];
      testHaskellDepends = [ ];
      benchmarkHaskellDepends = [ ];
      doCheck = false;
      doHaddock = false;
      enableLibraryProfiling = false;
    });
  library = libraryWith { };
in
{
  msgpack-types = library "msgpack-types" ../../../../hs-msgpack-types;
  msgpack-binary = library "msgpack-binary" ../../../../hs-msgpack-binary;
  msgpack-arbitrary = library "msgpack-arbitrary" ../../../../hs-msgpack-arbitrary;
  toxcore = doJailbreak (library "toxcore" ../../../../hs-toxcore);
  schema = library "schema" ../../../../hs-schema;
  toxsync = library "toxsync" ../../../../hs-toxsync;
  tox = library "tox" ../../..;
  toxcore-c = libraryWith { toxcore = pkgs.callPackage ./c-toxcore.nix { }; } "toxcore-c" ../../../../hs-toxcore-c;
  tox-c = library "tox-c" ../../../c;
  toxav = libraryWith
    {
      libavcodec = pkgs.ffmpeg;
      ffmpeg = pkgs.ffmpeg;
      opus = pkgs.libopus;
    } "toxav" ../../../../hs-toxav;
  # On Android, hs-toxav links the NDK MediaCodec library directly.
  mediandk = null;
  qrcode-core = doJailbreak (markUnbroken super.qrcode-core);
  # Release 2.1.3 does not yet allow containers 0.8 from GHC 9.14.
  lens-family = doJailbreak super.lens-family;
  lens-family-core = doJailbreak super.lens-family-core;
  # A test of it needs an IPv6 address. Build sandboxes may have none.
  network = pkgs.haskell.lib.dontCheck super.network;
}

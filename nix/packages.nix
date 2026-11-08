# Overrides for Haskell packages that are broken, too old, or missing in
# nixpkgs. Our own packages (hs-toxcore, hs-toxsync, hs-tox, hs-toxav, and the
# msgpack packages) come from the local workspace checkouts.
pkgs: self: super:
let
  inherit (pkgs.lib) fileset;
  inherit (pkgs.haskell.lib) doJailbreak markUnbroken overrideCabal;

  # Build only the library. Tools and tests pull in extra dependencies we don't
  # need, and some of them can't be built for Android.
  libraryWith = args: name: dir: overrideCabal
    (self.callCabal2nix name
      (pkgs.runCommand "${name}-library" { } ''
        cp -r --no-preserve=mode ${fileset.toSource {
          root = dir;
          fileset = fileset.unions [
            (dir + "/${name}.cabal")
            (dir + "/LICENSE")
            (dir + "/src")
            (fileset.maybeMissing (dir + "/cbits"))
            (fileset.maybeMissing (dir + "/native"))
          ];
        }} $out
        sed -i '/^\(executable\|test-suite\|benchmark\) /,$d' $out/${name}.cabal
      '')
      args)
    (_: { doCheck = false; });
  library = libraryWith { };
in
{
  msgpack-types = library "msgpack-types" ../../hs-msgpack-types;
  msgpack-binary = library "msgpack-binary" ../../hs-msgpack-binary;
  msgpack-arbitrary = library "msgpack-arbitrary" ../../hs-msgpack-arbitrary;
  toxcore = doJailbreak (library "toxcore" ../../hs-toxcore);
  schema = library "schema" ../../hs-schema;
  toxsync = library "toxsync" ../../hs-toxsync;
  tox = library "tox" ../.;
  toxcore-c = libraryWith { toxcore = pkgs.callPackage ./c-toxcore.nix { }; } "toxcore-c" ../../hs-toxcore-c;
  tox-c = library "tox-c" ../c;
  tox-lean = libraryWith
    {
      toxengine = pkgs.callPackage ./lean-toxcore.nix { };
      # Pass the C libraries rather than the Haskell packages with these names.
      inherit (pkgs) libsodium;
      uv = pkgs.libuv;
    } "tox-lean" ../lean;
  toxav = libraryWith
    {
      libavcodec = pkgs.ffmpeg;
      ffmpeg = pkgs.ffmpeg;
      opus = pkgs.libopus;
    } "toxav" ../../hs-toxav;
  # GHC can lose the result of a safe foreign call in a thunk that two threads
  # evaluate (https://gitlab.haskell.org/ghc/ghc/-/issues/28077). Then the size of
  # a key is wrong until the program ends. The functions that return these sizes
  # don't need a safe call.
  saltine = overrideCabal super.saltine (old: {
    postPatch = (old.postPatch or "") + ''
      grep -rl --include='*.hs' 'foreign import' src | xargs sed -i -z -E \
        's/(foreign import ccall)( "[a-z0-9_]+"\n +[a-z0-9_]+ *:: *C[A-Za-z]+\n)/\1 unsafe\2/g'
    '';
  });
  # On Android, hs-toxav links the NDK MediaCodec library directly.
  mediandk = null;
  qrcode-core = doJailbreak (markUnbroken super.qrcode-core);
  # Version 2.1.3 doesn't allow containers 0.8 from GHC 9.14 yet.
  lens-family = doJailbreak super.lens-family;
  lens-family-core = doJailbreak super.lens-family-core;
  # One of the tests needs an IPv6 address, which build sandboxes might not
  # have.
  network = pkgs.haskell.lib.dontCheck super.network;
}

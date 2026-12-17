# Shared library for the Android app.
{ androidArch ? "aarch64" }:
let
  hatter = import ./hatter.nix;
  inherit (hatter) sources;
  lib = import "${hatter.src}/nix/lib.nix" { inherit sources androidArch; };
  hatterSrc = import "${hatter.src}/nix/hatter-src.nix" { inherit sources; };
  inherit (lib) androidPkgs;
  # Build statically with PIC so we can link it into the app library (Android
  # doesn't ship libsodium).
  libsodium = androidPkgs.libsodium.overrideAttrs
    (old: {
      dontDisableStatic = true;
      configureFlags = (old.configureFlags or [ ]) ++ [ "--with-pic" ];
    });
  # Build the call codecs statically. nixpkgs configures libvpx for Linux and
  # adds -lpthread, but on Android pthreads are in libc. We also disable the
  # libvpx executables because the Android target links them with -static.
  libvpx = androidPkgs.libvpx.overrideAttrs (old: {
    env = (old.env or { }) // { NIX_LDFLAGS = ""; };
    outputs = [ "out" "dev" ];
    postPatch = (old.postPatch or "") + ''
      sed -i 's/check_add_ldflags -static/true/' build/make/configure.sh
    '';
    configureFlags = map
      (f: {
        "--target=arm64-linux-gcc" = "--target=arm64-android-gcc";
        "--enable-shared" = "--disable-shared";
      }.${f} or f)
      old.configureFlags
    ++ [ "--disable-examples" "--disable-tools" "--disable-unit-tests" ];
  });
  libopus = androidPkgs.libopus.overrideAttrs (old: {
    mesonFlags = old.mesonFlags ++ [ "-Ddefault_library=static" "-Dextra-programs=disabled" "-Dtests=disabled" ];
  });
  ffmpeg = (androidPkgs.callPackage ./ffmpeg.nix { inherit libvpx; }).overrideAttrs (old: {
    configureFlags = map (f: if f == "--target_os=linux" then "--target_os=android" else f) old.configureFlags
      ++ [ "--enable-pic" ];
  });
  # C backend for hs-tox. We reuse the shared static c-toxcore build that all
  # our Android apps use.
  c-toxcore = (import ../../../../c-toxcore/other/android { }).prefixes.${
    { aarch64 = "arm64-v8a"; armv7a = "armeabi-v7a"; }.${androidArch}
  };
  # Static libuv for the lean-toxcore engine (needed by the Lean runtime).
  # libuv references posix_spawn (added in Android API 28), which it never
  # calls on Android, so we mark unavailable symbols weak.
  libuv = androidPkgs.libuv.overrideAttrs (old: {
    dontDisableStatic = true;
    configureFlags = (old.configureFlags or [ ]) ++ [ "--enable-static" "--disable-shared" "--with-pic" ];
    env = (old.env or { }) // {
      NIX_CFLAGS_COMPILE = "-D__ANDROID_UNAVAILABLE_SYMBOLS_ARE_WEAK__ -Wno-unguarded-availability";
    };
    doCheck = false;
  });
  lean-toxcore = androidPkgs.callPackage ../../../nix/lean-toxcore.nix { inherit libsodium libuv; };
  # Needed for SQLCipher. We only use libcrypto, and kernel TLS doesn't build
  # on Android.
  openssl = (androidPkgs.openssl.override { static = true; }).overrideAttrs (old: {
    configureFlags = (old.configureFlags or [ ]) ++ [ "no-ktls" "no-tests" ];
  } // androidPkgs.lib.optionalAttrs androidPkgs.stdenv.hostPlatform.isAarch64 {
    # Nixpkgs picks linux-generic64 here, which has no assembly code. SQLCipher
    # is many times slower without the AES instructions.
    configureScript = "./Configure linux-aarch64";
  });
  crossDeps = import "${hatter.src}/nix/cross-deps.nix" {
    inherit sources androidArch hatterSrc;
    # Disable profiling because Hatter is built without profiling libraries.
    hpkgs = hatter.pkgs.lib.composeExtensions (import ../../../nix/packages.nix hatter.pkgs)
      (self: super: {
        saltine = super.saltine.override { inherit libsodium; };
        direct-sqlite = import ./sqlcipher.nix { pkgs = hatter.pkgs; inherit openssl; } super.direct-sqlite;
        toxcore-c = super.toxcore-c.override { toxcore = c-toxcore; };
        tox-lean = super.tox-lean.override { toxengine = lean-toxcore; inherit libsodium; uv = libuv; };
        toxav = super.toxav.override {
          libavcodec = ffmpeg;
          inherit ffmpeg;
          opus = libopus;
        };
        htox = with hatter.pkgs.haskell.lib; import ./version.nix hatter.pkgs [ ../platform hatter.src ]
          (disableLibraryProfiling (dontCheck (self.callCabal2nix "htox" (hatter.app hatter.pkgs) { inherit openssl; })));
      });
    consumerCabal2Nix = import ./main.nix;
  };
in
lib.mkAndroidLib {
  inherit hatterSrc crossDeps;
  pname = "htox";
  mainModule = ../app/Main.hs;
  # Needed for the Tox threads.
  threadedRts = true;
  # Run Haskell on 4 cores so rendering on the UI thread doesn't have to wait
  # for Tox or sync work. Each core keeps the default 4MB nursery; a larger one
  # makes minor GCs rarer but longer, because new sync events survive them. We
  # use the non-moving collector to keep major GC pauses short (copying a large
  # sync store stops all threads for about 100ms).
  #
  # -T enables the heap and GC stats on the debug screen. We don't pass -hT,
  # because with heap profiling enabled the non-moving collector also stops all
  # threads during marking.
  #
  # -xr16g reserves 16GB of address space, not the default 1TB, which
  # sometimes crashes under the arm64 translation in x86_64 emulators.
  rtsOpts = "-N4 -qn2 --nonmoving-gc -T -xr16g";
  extraLinkObjects = [
    "${c-toxcore}/lib/libtoxcore.a"
    "${libsodium}/lib/libsodium.a"
    "${openssl.out}/lib/libcrypto.a"
    "${ffmpeg.lib or ffmpeg}/lib/libavcodec.a"
    "${ffmpeg.lib or ffmpeg}/lib/libavutil.a"
    "${libvpx}/lib/libvpx.a"
    "${libopus}/lib/libopus.a"
    "${lean-toxcore}/lib/libtoxengine.a"
    # Keep Lean's internal symbols out of libhatter.so's dynamic symbol table so
    # --gc-sections can drop unused code from the engine and Lean stdlib.
    "-Wl,--exclude-libs,libtoxengine.a"
    "${libuv}/lib/libuv.a"
    # The Lean runtime is written in C++.
    "-lc++_static"
    "-lc++abi"
    "-lmediandk"
  ];
}

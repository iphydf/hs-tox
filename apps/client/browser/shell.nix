# Shell for building the hTox web page with build.sh. This provides the GHC wasm
# toolchain, Node.js (for Hatter), and wasm32-wasi builds of libcrypto, libopus,
# and libsodium.
{ pkgs ? (import ../nix/hatter.nix).pkgs }:
let
  ghcWasm = (builtins.getFlake "gitlab:haskell-wasm/ghc-wasm-meta/8079eb96bbc63823d99ad8acaff0765532625474?host=gitlab.haskell.org").packages.${pkgs.stdenv.hostPlatform.system};

  # Build a static C library for wasm32-wasi. We pass -fPIC because GHC also
  # links it into a shared library.
  wasi = drv: flags: pkgs.stdenvNoCC.mkDerivation {
    pname = "${drv.pname}-wasm32-wasi";
    inherit (drv) version src;
    nativeBuildInputs = [ ghcWasm.all_9_14 ];
    env.CFLAGS = "-O2 -fPIC";
    dontDisableStatic = true;
    configureFlags = [
      "--host=wasm32-wasi"
      "CC=wasm32-wasi-clang"
      "LD=wasm-ld"
      "AR=llvm-ar"
      "RANLIB=llvm-ranlib"
      "--disable-shared"
    ] ++ flags;
  };

  # Opus comes from a git archive without a configure script, so we
  # cross-compile the nixpkgs package instead (it uses Meson and already
  # includes the models).
  opus = pkgs.libopus.overrideAttrs (old: {
    pname = "libopus-wasm32-wasi";
    nativeBuildInputs = old.nativeBuildInputs ++ [ ghcWasm.all_9_14 ];
    mesonFlags = old.mesonFlags ++ [
      "--cross-file=${pkgs.writeText "wasm32-wasi.ini" ''
        [binaries]
        c = 'wasm32-wasi-clang'
        ar = 'llvm-ar'
        ranlib = 'llvm-ranlib'

        [built-in options]
        c_args = ['-fPIC', '-fno-stack-protector']

        [host_machine]
        system = 'wasi'
        cpu_family = 'wasm32'
        cpu = 'wasm32'
        endian = 'little'
      ''}"
      "-Ddefault_library=static"
      "-Dextra-programs=disabled"
      "-Dtests=disabled"
      "-Dintrinsics=disabled"
      "-Drtcd=disabled"
    ];
    doCheck = false;
  });
  sodium = wasi pkgs.libsodium [
    "--disable-pie"
    "--disable-ssp"
    "--without-pthreads"
  ];

  # Only libcrypto, because WASI has no sockets for libssl.
  crypto = pkgs.stdenvNoCC.mkDerivation {
    pname = "libcrypto-wasm32-wasi";
    inherit (pkgs.openssl) version src;
    nativeBuildInputs = [ ghcWasm.all_9_14 pkgs.perl ];
    postPatch = "patchShebangs Configure";
    configurePhase = ''
      ./Configure linux-generic32 --prefix=$out --libdir=lib \
        no-asm no-async no-dso no-engine no-shared no-sock no-tests no-threads no-ui-console no-posix-io \
        CC=wasm32-wasi-clang AR=llvm-ar RANLIB=llvm-ranlib CFLAGS="-O2 -fPIC" \
        CPPFLAGS="-D_WASI_EMULATED_GETPID -D_WASI_EMULATED_MMAN -D_WASI_EMULATED_PROCESS_CLOCKS -D_WASI_EMULATED_SIGNAL"
    '';
    buildPhase = "make -j$NIX_BUILD_CORES build_generated libcrypto.a";
    installPhase = ''
      install -Dm644 libcrypto.a $out/lib/libcrypto.a
      cp -r include $out/include
    '';
  };
in
pkgs.mkShell {
  packages = [ ghcWasm.all_9_14 pkgs.pkg-config ];
  LIBCRYPTO = crypto;
  PKG_CONFIG_LIBDIR = "${pkgs.lib.getDev opus}/lib/pkgconfig:${sodium}/lib/pkgconfig";
}

# Shell for building the hTox web page with build.sh. Provides the GHC wasm
# toolchain, Node.js for Hatter and wasm32-wasi libopus and libsodium.
{ pkgs ? import <nixpkgs> { } }:
let
  ghcWasm = (builtins.getFlake "gitlab:haskell-wasm/ghc-wasm-meta/8079eb96bbc63823d99ad8acaff0765532625474?host=gitlab.haskell.org").packages.${pkgs.stdenv.hostPlatform.system};

  # A static C library for wasm32-wasi. GHC links it into a shared one as
  # well, so it's position independent.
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

  # Opus comes from a git archive without a configure script. We cross
  # compile the nixpkgs package, which uses Meson and brings the models.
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
in
pkgs.mkShell {
  packages = [ ghcWasm.all_9_14 pkgs.pkg-config ];
  PKG_CONFIG_LIBDIR = "${pkgs.lib.getDev opus}/lib/pkgconfig:${sodium}/lib/pkgconfig";
}

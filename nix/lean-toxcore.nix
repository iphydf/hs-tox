# Build the lean-toxcore engine from the local checkout as a single static
# library. It bundles the Lean runtime and the subset of the Lean standard
# library that the engine uses. Lean compiles to C, so the result targets
# whichever platform the C compiler is configured for.
{ lib, stdenv, lean4, python3, libsodium, libuv }:
let
  # The Lean runtime is C++20 and requires these defines.
  defines = "-std=c++20 -DLEAN_MULTI_THREAD -DLEAN_EXPORTING -DNDEBUG";
  # Runtime source files from the Lean build, excluding OpenSSL (we don't call
  # it).
  runtime = [
    "debug" "thread" "mpz" "utf8" "object" "apply" "exception" "interrupt" "memory" "stackinfo"
    "compact" "init_module" "io" "hash" "byteslice" "platform" "alloc" "allocprof" "sharecommon"
    "stack_overflow" "process" "object_ref" "mpn" "mutex" "libuv"
    "uv/net_addr" "uv/event_loop" "uv/timer" "uv/tcp" "uv/udp" "uv/dns" "uv/system" "uv/signal"
  ];
in
stdenv.mkDerivation {
  pname = "lean-toxcore-engine";
  version = "checkout";
  src = lib.fileset.toSource {
    root = ../../lean-toxcore;
    fileset = lib.fileset.unions [
      ../../lean-toxcore/Tox
      ../../lean-toxcore/tools/lean_compile.py
      ../../lean-toxcore/tools/lean_closure.py
    ];
  };
  # Lean runs on the build machine.
  nativeBuildInputs = [ lean4 python3 ];
  # Link-time dependencies for the engine and the Lean runtime.
  propagatedBuildInputs = [ libsodium libuv ];
  leanSource = lean4.src;
  buildPhase = ''
    runHook preBuild
    lean=$(command -v lean)
    prefix=$(lean --print-prefix)

    # Compile the engine modules to C (skip Tox/Client and the async Tox/Io
    # runtime, which are for Lean programs; the engine only uses
    # Tox/Io/Interface.lean).
    sources=$(find Tox -name '*.lean' ! -path 'Tox/Client/*' \
      ! \( -path 'Tox/Io/*' ! -path 'Tox/Io/Interface.lean' \) | sort)
    modules=()
    for source in $sources; do
      module=''${source%.lean}
      modules+=("''${module//\//.}=$source")
    done
    python3 tools/lean_compile.py "$lean" out "''${modules[@]}"

    # Compile the required Lean library modules to C. Lean only ships them
    # precompiled for the build host.
    python3 tools/lean_closure.py "$leanSource/src" $sources >library.txt
    compile() {
      target="library/''${1%%=*}.c"
      lean -R "$leanSource/src" "''${1#*=}" -c "$target"
    }
    export -f compile
    export leanSource
    mkdir library
    xargs -P "$NIX_BUILD_CORES" -n 1 bash -c 'compile "$0"' <library.txt

    # Copy Lean headers and configure the runtime without mimalloc or GMP.
    mkdir -p include/lean
    cp "$leanSource"/src/include/lean/*.h "$prefix/include/lean/version.h" include/lean/
    printf '#pragma once\n#include <lean/version.h>\n#define LEAN_IS_STAGE0 0\n' >include/lean/config.h
    printf '#define LEAN_GITHASH ""\n' >include/githash.h
    flags="-O2 -fPIC -pthread -ffunction-sections -fdata-sections -Iinclude -I$leanSource/src"

    mkdir -p objects/runtime/uv objects/library objects/engine
    for file in ${toString runtime}; do
      echo "$CXX $flags ${defines} -c $leanSource/src/runtime/$file.cpp -o objects/runtime/$file.o"
    done >commands.txt
    for source in library/*.c; do
      echo "$CC $flags -c $source -o objects/$source.o"
    done >>commands.txt
    number=0
    for source in $(find out -name '*.c') Tox/Engine/engine.c Tox/Crypto/sodium.c; do
      number=$((number + 1))
      echo "$CC $flags -c $source -o objects/engine/$number.o"
    done >>commands.txt
    xargs -P "$NIX_BUILD_CORES" -I '{}' sh -c '{}' <commands.txt

    $AR rcs libtoxengine.a $(find objects -name '*.o')
    runHook postBuild
  '';
  # Link and run a quick check so we catch an incomplete library here rather
  # than when linking callers.
  doCheck = stdenv.buildPlatform.canExecute stdenv.hostPlatform;
  checkPhase = ''
    runHook preCheck
    printf '#include <stdbool.h>\nbool tox_engine_init(void);\nint main(void) { return tox_engine_init() ? 0 : 1; }\n' >check.c
    $CC -c check.c -o check.o
    $CXX check.o libtoxengine.a -luv -lsodium -lm -ldl -pthread -o check
    ./check
    runHook postCheck
  '';
  installPhase = ''
    runHook preInstall
    install -Dm644 libtoxengine.a "$out/lib/libtoxengine.a"
    install -Dm644 Tox/Engine/tox_engine.h "$out/include/tox_engine.h"
    runHook postInstall
  '';
}

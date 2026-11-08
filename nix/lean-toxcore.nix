# Build the lean-toxcore engine from the local checkout as a single static
# library. It bundles the Lean runtime and the subset of the Lean standard
# library that the engine uses. Lean compiles to C, so the result targets
# whichever platform the C compiler is configured for.
{ lib, stdenv, callPackage, lean4, python3, libsodium, libuv }:
let
  runtime = callPackage ../../lean-toxcore/tools/lean-runtime.nix { inherit libuv; };
in
stdenv.mkDerivation {
  pname = "lean-toxcore-engine";
  version = "checkout";
  passthru = { inherit runtime; };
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
  buildPhase = ''
    runHook preBuild
    lean=$(command -v lean)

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

    missing=$(python3 tools/lean_closure.py ${lean4.src}/src $sources | cut -d= -f1 | sort | comm -23 - ${runtime}/lib/modules.txt)
    if [ -n "$missing" ]; then
      echo "Add these to lean-runtime.nix:" $missing
      exit 1
    fi

    flags="-O2 -fPIC -pthread -ffunction-sections -fdata-sections -I${runtime}/include"
    mkdir objects
    number=0
    for source in $(find out -name '*.c') Tox/Engine/engine.c Tox/Crypto/sodium.c; do
      number=$((number + 1))
      echo "$CC $flags -c $source -o objects/$number.o"
    done >commands.txt
    xargs -P "$NIX_BUILD_CORES" -I '{}' sh -c '{}' <commands.txt

    cp --no-preserve=mode ${runtime}/lib/liblean.a libtoxengine.a
    $AR rs libtoxengine.a objects/*.o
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

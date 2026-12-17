# Build c-toxcore from the local checkout providing all hs-toxcore-c bindings.
{ lib, stdenv, cmake, pkg-config, libsodium, libopus, libvpx }:
stdenv.mkDerivation {
  pname = "c-toxcore";
  version = "checkout";
  src = lib.fileset.toSource {
    root = ../../../../c-toxcore;
    fileset = lib.fileset.gitTrackedWith { recurseSubmodules = true; } ../../../../c-toxcore;
  };
  nativeBuildInputs = [ cmake pkg-config ];
  buildInputs = [ libsodium libopus libvpx ];
  cmakeFlags = [
    # Log warnings and errors in hTox.
    "-DMIN_LOGGER_LEVEL=WARNING"
    "-DUNITTEST=OFF"
    "-DDHT_BOOTSTRAP=OFF"
    "-DBOOTSTRAP_DAEMON=OFF"
    "-DMUST_BUILD_TOXAV=ON"
    # The binding includes tox_event.h and tox_events.h.
    "-DEXPERIMENTAL_API=ON"
    "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
    # Set relative install paths expected by toxcore.pc.
    "-DCMAKE_INSTALL_LIBDIR=lib"
    "-DCMAKE_INSTALL_INCLUDEDIR=include"
  ];
}

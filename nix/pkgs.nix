# The nixpkgs that builds and tests use.
import (builtins.fetchTarball {
  url = "https://releases.nixos.org/nixpkgs/nixpkgs-26.11pre1126808.619c39f6eac5/nixexprs.tar.xz";
  sha256 = "sha256-3Xq+XlDu5l+UJ0cc+Jigs84+tz7Qu92NgXVHgJwC52M=";
}) { }

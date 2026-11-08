# The nixpkgs that builds and tests use.
import (builtins.fetchTarball {
  url = "https://releases.nixos.org/nixpkgs/nixpkgs-27.05pre1140914.5845f98838c9/nixexprs.tar.xz";
  sha256 = "sha256-xAEEzGwcA8fmOi+Ru9FYV3NxOk5dY4TaR9F99weRPB4=";
}) { }

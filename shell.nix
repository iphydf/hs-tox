# Build and test: `nix-shell --run 'cabal test'`.
let
  pkgs = import nix/pkgs.nix;
  hpkgs = (import nix/hpkgs.nix { inherit pkgs; }).extend (self: super: {
    tox = self.callCabal2nix "tox" ./. { };
  });
in
hpkgs.shellFor {
  packages = ps: [ ps.tox ];
  nativeBuildInputs = [ pkgs.cabal-install ];
}

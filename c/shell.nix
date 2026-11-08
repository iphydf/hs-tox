# Build: `nix-shell --run 'cabal build'`.
let
  pkgs = import ../nix/pkgs.nix;
  hpkgs = (import ../nix/hpkgs.nix { inherit pkgs; }).extend (self: super: {
    tox-c = self.callCabal2nix "tox-c" ./. { };
  });
in
hpkgs.shellFor {
  packages = ps: [ ps.tox-c ];
  nativeBuildInputs = [ pkgs.cabal-install ];
}

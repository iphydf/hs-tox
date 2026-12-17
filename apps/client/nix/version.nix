# Tell builds of hTox apart. We use a hash of all inputs as the version.
# `others` are the inputs that aren't part of the Haskell package.
pkgs: others: htox:
let
  # We need the content of a path, not only its name.
  inputs = [ htox.drvPath ] ++ map (path: "${path}") others;
  version = builtins.substring 0 8 (builtins.hashString "sha256" (toString inputs));
in
pkgs.haskell.lib.overrideCabal htox (old: {
  postPatch = (old.postPatch or "") + ''
    substituteInPlace src/HTox/Version.hs --replace-fail '"dev"' '"${version}"'
  '';
})

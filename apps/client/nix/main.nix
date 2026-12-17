# Dependencies of Main.hs. We compile it without a package for phone apps.
{ mkDerivation, base, lib, htox, tox, tox-c, tox-lean }:
mkDerivation {
  pname = "htox-main";
  version = "0.1.0";
  libraryHaskellDepends = [ base htox tox tox-c tox-lean ];
  license = lib.licenses.gpl3Only;
}

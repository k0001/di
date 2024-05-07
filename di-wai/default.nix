{ mkDerivation, base, clock, df1-wai, di-df1, lib, vault, wai }:
mkDerivation {
  pname = "di-wai";
  version = "0.1";
  src = ./.;
  libraryHaskellDepends = [ base clock df1-wai di-df1 vault wai ];
  homepage = "https://github.com/k0001/di";
  description = "Di logging for WAI requests and responses";
  license = lib.licenses.bsd3;
}

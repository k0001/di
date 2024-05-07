{ mkDerivation, base, clock, df1-wai, di-df1, lib, wai }:
mkDerivation {
  pname = "di-wai";
  version = "0.2";
  src = ./.;
  libraryHaskellDepends = [ base clock df1-wai di-df1 wai ];
  homepage = "https://github.com/k0001/di";
  description = "Di logging for WAI requests and responses";
  license = lib.licenses.bsd3;
}

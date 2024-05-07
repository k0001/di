{ mkDerivation, base, bytestring, df1, http-types, lib, text, wai
}:
mkDerivation {
  pname = "df1-wai";
  version = "0.1";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring df1 http-types text wai
  ];
  homepage = "https://github.com/k0001/di";
  description = "Df1 log formatting for WAI requests and responses";
  license = lib.licenses.bsd3;
}

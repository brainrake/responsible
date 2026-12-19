{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { self, nixpkgs }: {
    packages.x86_64-linux.default = (nixpkgs.legacyPackages.x86_64-linux.idris2Packages.buildIdris {
      src = self;
      ipkgName = "responsible";
      idrisLibraries = [ ];
      doCheck = true;
      checkPhase = "./test.sh";
      postInstall = ''
        idris2 --mkdoc responsible.ipkg
        mv build/docs "$out/docs"
      '';
    }).library';
  };
}

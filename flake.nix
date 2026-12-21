{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { self, nixpkgs }:
    let pkgs = nixpkgs.legacyPackages.x86_64-linux; in {
      packages.x86_64-linux.default = (pkgs.idris2Packages.buildIdris {
        src = self;
        ipkgName = "responsible";
        idrisLibraries = [ ];
        preBuild = "./build.sh --prepare";
        doCheck = true;
        nativeCheckInputs = [ pkgs.nodejs ];
        checkPhase = "./test.sh";
        postInstall = ''
          idris2 --mkdoc responsible.ipkg
          mv build/docs "$out/docs"
        '';
      }).library';
    };
}

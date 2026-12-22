{
  description = "Nyxt - the hacker's browser, packaged from the upstream release binaries";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      version = "5.3.3";
      releaseUrl = "https://github.com/atlas-engineer/nyxt/releases/download/${version}";

      linux = nixpkgs.legacyPackages.x86_64-linux;
      darwin = nixpkgs.legacyPackages.aarch64-darwin;
    in
    {
      packages.x86_64-linux.default = linux.appimageTools.wrapType2 {
        pname = "nyxt";
        inherit version;
        src = linux.fetchurl {
          url = "${releaseUrl}/Nyxt-${version}-x86_64.AppImage";
          sha256 = "8b2c7e7afbd25a313071a16f24223f28d7789e3720f13bc736881eb23697238f";
        };
      };

      packages.aarch64-darwin.default = darwin.stdenvNoCC.mkDerivation {
        pname = "nyxt";
        inherit version;
        src = darwin.fetchurl {
          url = "${releaseUrl}/Nyxt-${version}-macOS-arm64.app.tar.gz";
          sha256 = "6c4a4bd33ff1d034732f2ef5577c42e4fb5e7cfcc96f8b35b78a19556757ad3d";
        };
        sourceRoot = ".";
        installPhase = ''
          runHook preInstall
          mkdir -p $out/Applications
          cp -R *.app $out/Applications/
          runHook postInstall
        '';
      };
    };
}

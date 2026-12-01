{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    gbdk = {
      url = "github:cleggacus/nix-gbdk-2020";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      gbdk,
    }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
    in
    {
      devShells.${system}.default = pkgs.mkShell {
        packages = with pkgs; [
          gbdk.packages.x86_64-linux.default
          gnumake
          mesen
        ];

        shellHook = ''
          export PATH=${gbdk.packages.x86_64-linux.default}/bin:$PATH
          export LD_LIBRARY_PATH="${pkgs.stdenv.cc.cc.lib}/lib"
          export GBDK_HOME=${gbdk.packages.x86_64-linux.default}/
        '';
      };
    };
}

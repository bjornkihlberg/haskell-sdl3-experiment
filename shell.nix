{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = [
    pkgs.cabal-install
    pkgs.ghc
    pkgs.fourmolu
    pkgs.haskellPackages.haskell-language-server
    pkgs.haskellPackages.hspec-discover
    pkgs.clang-tools
  ];

  buildInputs = [
    pkgs.shaderc
    pkgs.sdl3
    pkgs.sdl3-image
    pkgs.zlib
  ];

  shellHook = ''
    # Needed for HLS to recognize SDL3 lib:
    export LD_LIBRARY_PATH=${pkgs.sdl3}/lib:$LD_LIBRARY_PATH
    export LD_LIBRARY_PATH=${pkgs.sdl3-image.lib}/lib:$LD_LIBRARY_PATH
    export LD_LIBRARY_PATH=${pkgs.shaderc.lib}/lib:$LD_LIBRARY_PATH
    export LD_LIBRARY_PATH=${pkgs.zlib}/lib:$LD_LIBRARY_PATH
  '';
}

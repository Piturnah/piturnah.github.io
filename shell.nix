{
  # nixos-26.11, pinned so that local builds and CI use the same prebuilt
  # Haskell packages from the NixOS binary cache.
  pkgs ? import (fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/ff8c1669a92f2e940794464130164ea73ed8c9a6.tar.gz";
    sha256 = "08zzv80i1h9skaxivx06dzsya09ppd9dzj8fhivnamgdkad6147j";
  }) {},
  # CI only needs to build the site, not the editor tooling.
  ci ? false,
}:
pkgs.mkShell {
  nativeBuildInputs = with pkgs; [
    cabal-install
    (haskellPackages.ghcWithPackages (p: with p; [
      blaze-html
      crypton
      hakyll
      pandoc
      skylighting
    ]))
    zlib
  ] ++ lib.optionals (!ci) [
    haskellPackages.haskell-language-server
    haskellPackages.fourmolu
  ];
}

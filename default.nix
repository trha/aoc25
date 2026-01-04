with import <nixpkgs> { };
{
  shell = mkShell {
    nativeBuildInputs = [
      llvmPackages_15.clang
      llvmPackages_15.llvm
      pkg-config
      zlib
      gmp
      libiconv
      libffi
      haskell-language-server
      ghc
      cabal-install
      z3
    ];
  };
}

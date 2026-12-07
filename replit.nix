{ pkgs }: {
  deps = with pkgs; [
    clang
    just
    zig
    ghc
    cabal-install
  ];
}

with import <nixpkgs> { };

pkgs.mkShell {
  buildInputs = with pkgs; [
    nak
    just
    jq
    git
  ];
}

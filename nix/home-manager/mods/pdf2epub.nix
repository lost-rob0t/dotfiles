{
  config,
  pkgs,
  ...
}:
let
  pdf2epub = pkgs.writeShellApplication {
    name = "pdf2epub";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.findutils
    ];
    text = builtins.readFile ../../../scripts/pdf2epub;
  };
in
{
  home.packages = [
    pkgs.calibre
    pdf2epub
  ];
}

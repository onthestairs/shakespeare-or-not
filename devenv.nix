{
  pkgs,
  lib,
  config,
  inputs,
  ...
}:

{
  packages = [
    pkgs.git
    pkgs.janet
    pkgs.gnupatch
    pkgs.typst
    pkgs.nushell
  ];

  scripts.folio.exec = ''
    exec janet "$DEVENV_ROOT/folio.janet" "$@"
  '';

  processes.site.exec = "janet $DEVENV_ROOT/folio.janet serve";

  enterShell = ''
    echo "folio: serve | build | record N -m MSG | check | book | new"
  '';

  enterTest = ''
    janet test/run.janet
    nu check.nu
  '';
}

{
  delib,
  pkgs,
  host,
  lib,
  ...
}:
delib.module {
  name = "iets";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.isDesktop;
    };

  nixos.ifEnabled = {
    environment.systemPackages = [ pkgs.iets ];
  };
}

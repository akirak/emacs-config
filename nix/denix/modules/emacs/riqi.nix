{
  delib,
  host,
  inputs,
  pkgs,
  ...
}:
delib.module {
  name = "riqi";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.isDesktop;
    };

  home.always.imports = [
    inputs.riqi.homeManagerModules.default
  ];

  home.ifEnabled = {
    services.riqi.enable = true;
  };
}

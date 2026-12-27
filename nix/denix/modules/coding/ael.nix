{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "ael";

  options =
    with delib;
    moduleOptions {
      enable = boolOption (host.codingFeatured && host.isDesktop);

      package = packageOption pkgs.ael;
    };

  home.ifEnabled = { cfg, ... }: {
    home.packages = [ cfg.package ];
  };
}

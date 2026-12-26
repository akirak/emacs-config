{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "repotics";

  options =
    with delib;
    moduleOptions {
      enable = boolOption (host.codingFeatured && host.isDesktop);

      package = packageOption pkgs.repotics;
    };

  home.ifEnabled = { cfg, ... }: {
    home.packages = [ cfg.package ];
  };
}

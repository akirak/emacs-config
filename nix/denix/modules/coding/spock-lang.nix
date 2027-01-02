# SPDX-License-Identifier: MIT
{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "spock-lang";

  options =
    with delib;
    moduleOptions {
      enable = boolOption (host.codingFeatured && host.isDesktop);

      package = packageOption pkgs.spock-lang;
    };

  home.ifEnabled = { cfg, ... }: {
    home.packages = [ cfg.package ];
  };
}

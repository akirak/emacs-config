{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "tailcat";
  options =
    with delib;
    moduleOptions {
      enable = boolOption host.isDesktop;
    };

  home.ifEnabled = {
    home.packages = [ pkgs.tailcat ];
  };
}

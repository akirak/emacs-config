{
  delib,
  pkgs,
  host,
  ...
}:
delib.module {
  name = "agent-plugins.mattpocock";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.mattpocock-skills;
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      agent-plugins.sources.mattpocock-skills = {
        path = cfg.src;
        default = false;
      };
    };
}

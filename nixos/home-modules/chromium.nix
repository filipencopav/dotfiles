{
  config,
  util,
  pkgs,
  ...
}:
let
  wrap-nixgl = util.wrap-nixgl-if config.my.nixgl.enable config;
in
{
  home.packages = [
    (wrap-nixgl pkgs.ungoogled-chromium)
  ];
}

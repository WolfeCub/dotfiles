_: {
  flake.homeModules.rio = {
    pkgs,
    dfRoot,
    ...
  }: {
    home.packages = with pkgs; [
      rio
    ];

    xdg.configFile."rio".source = dfRoot + /rio/.config/rio;
  };
}

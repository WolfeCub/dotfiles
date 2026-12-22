{inputs, ...}: {
  flake.homeModules.rex = {dfRoot, ...}: {
    imports = [
      inputs.rex.homeModules.default
    ];

    services.rex.enable = true;

    # ~/.ssh/config is managed outside home-manager.
    programs.rex.sshGuard = false;

    # Recursive keeps ~/.config/rex writable: `rex terminfo setup` writes ssh_config there.
    xdg.configFile."rex" = {
      source = dfRoot + /rex/.config/rex;
      recursive = true;
    };
  };
}

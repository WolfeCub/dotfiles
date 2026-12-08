{inputs, ...}: {
  flake.homeModules.rex = {
    imports = [
      inputs.rex.homeModules.default
    ];

    services.rex.enable = true;

    # ~/.ssh/config is managed outside home-manager.
    programs.rex.sshGuard = false;
  };
}

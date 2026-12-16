_: {
  flake.nixosModules.user = {
    lib,
    pkgs,
    config,
    ...
  }: {
    users.users.wolfe = {
      shell = pkgs.zsh;
      isNormalUser = true;
      description = "Josh Wolfe";
      extraGroups = ["networkmanager" "wheel" "docker" "dialout"];
    };

    programs.zsh.enable = true;

    # Unable sshAgent unless we've enabled gnome-keyring somewhere
    programs.ssh.startAgent = !config.services.gnome.gnome-keyring.enable;

    # gcr-ssh-agent only exports its socket to the systemd user environment,
    # which the greetd-started session doesn't inherit
    environment.extraInit = lib.optionalString config.services.gnome.gcr-ssh-agent.enable ''
      if [ -z "$SSH_AUTH_SOCK" -a -n "$XDG_RUNTIME_DIR" ]; then
        export SSH_AUTH_SOCK="$XDG_RUNTIME_DIR/gcr/ssh"
      fi
    '';
  };
}

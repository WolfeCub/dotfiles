_: {
  flake.nixosModules.games = {
    pkgs,
    inputs,
    ...
  }: {
    programs.gamemode.enable = true;
    users.users.wolfe.extraGroups = ["gamemode"];
    programs.steam = {
      enable = true;
      extraCompatPackages = [inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.proton-ge];
      gamescopeSession.enable = true;
    };

    environment.systemPackages = with pkgs; [
      heroic
      bottles
      # Upstream Gale.desktop has `Exec=gale` without %u, so gale:// deep links
      # (e.g. sync login callback) launch Gale without the URL and get dropped.
      (symlinkJoin {
        name = "gale-${unstable.gale.version}";
        paths = [unstable.gale];
        postBuild = ''
          rm $out/share/applications/Gale.desktop
          sed 's|^Exec=gale$|Exec=gale %u|' ${unstable.gale}/share/applications/Gale.desktop \
            > $out/share/applications/Gale.desktop
          grep -q '^Exec=gale %u$' $out/share/applications/Gale.desktop
        '';
      })
    ];
  };
}

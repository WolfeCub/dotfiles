{inputs, ...}: {
  flake.nixosModules.mango = {...}: {
    imports = [
      inputs.mangowm.nixosModules.mango
    ];

    programs.mango.enable = true;
  };

  flake.homeModules.mangoConfig = {pkgs, ...}: {
    imports = [
      inputs.mangowm.hmModules.mango
    ];

    home.packages = [
      pkgs.playerctl
    ];

    wayland.windowManager.mango = let
      monitors = {
        primary = "DP-3";
        secondary = "HDMI-A-1";
        vertical = "DP-2";
      };
      mod = "ALT";
    in {
      enable = true;

      autostart_sh = ''
        noctalia &
        sleep 0.5 && mmsg -d focusmon,${monitors.primary} &
      '';

      settings = {
        gap_inner_horizontal = 0;
        gap_inner_vertical = 0;
        gap_outer_horizontal = 0;
        gap_outer_vertical = 0;
        border_px = 2;
        # Reduces input lag for gaming. Global but 2 = fullscreen-only
        allow_tearing = 2;

        focus_cross_monitor = 1;
        drag_tile_to_tile = 1;
        drag_tile_small = 0;
        auto_reload_config = 1;

        # Input
        repeat_delay = 230;
        repeat_rate = 40;

        # Visual
        focus_color = "0xbec7dbff";
        monocle_tab_mode = 1;
        group_bar_height = 25;
        group_bar_decorate_font_desc = "monospace Bold 11";
        group_bar_decorate_border_width = 2;

        monitor_rule = [
          # Left monitor
          "name:${monitors.secondary},scale:1.25,x:0,y:0"
          # Middle monitor (primary), vrr for variable refresh rate
          "name:${monitors.primary},scale:1.25,x:3072,y:0"
          # "name:${monitors.primary},scale:1.25,x:3072,y:0,vrr:1"
          # Right monitor (vertical), rr:1 = 90deg rotation
          "name:${monitors.vertical},scale:1,x:6144,y:0,rr:1"
        ];

        tag_rule = [
          "id:1,monitor_name:${monitors.primary},layout_name:dwindle"
          "id:2,monitor_name:${monitors.primary},layout_name:dwindle"
          "id:3,monitor_name:${monitors.primary},layout_name:dwindle"
          "id:4,monitor_name:${monitors.primary},layout_name:dwindle"
          "id:5,monitor_name:${monitors.primary},layout_name:dwindle"
          "id:1,monitor_name:${monitors.secondary},layout_name:dwindle"
          "id:1,monitor_name:${monitors.vertical},layout_name:dwindle"
        ];

        mousebind = [
          "${mod},btn_left,moveresize,curmove"
          "${mod},btn_right,moveresize,curresize"
        ];

        window_rule = let
          discord = "app_id:^([Dd]iscord|[Vv]esktop|com\\.discordapp\\.Discord|com\\.discord\\.libdiscord)$";
        in [
          # Auto fullscreen Discord on the vertical monitor
          "${discord},title:^(?!Discord Popout$),monitor:${monitors.vertical},is_fullscreen:1"
          # Popouts open titled "Discord Popout" before renaming themselves
          "${discord},title:^Discord Popout$,monitor:${monitors.primary}"
        ];

        bind = [
          "${mod},Return,spawn,noctalia msg panel-toggle launcher"
          "${mod},t,spawn,ghostty"
          "${mod},b,spawn,firefox-devedition"
          "${mod},slash,spawn,vesktop-mute"

          # Tag switching
          "${mod}+SHIFT,7,view,1,0"
          "${mod},bracketleft,view,2,0"
          "${mod}+SHIFT,bracketleft,view,3,0"
          "${mod}+SHIFT,bracketright,view,4,0"
          "${mod}+SHIFT,9,view,5,0"

          # Move window to tag
          "${mod}+CTRL+SHIFT,7,tag,1,0"
          "${mod}+CTRL,bracketleft,tag,2,0"
          "${mod}+CTRL+SHIFT,bracketleft,tag,3,0"
          "${mod}+CTRL+SHIFT,bracketright,tag,4,0"
          "${mod}+CTRL+SHIFT,9,tag,5,0"

          # Window bindings
          "${mod},q,killclient,"
          "${mod}+SHIFT,e,quit"
          "${mod},f,togglefullscreen,"
          "${mod},space,togglefloating,"
          "${mod},m,setlayout,monocle"
          "${mod},d,setlayout,dwindle"
          "${mod},TAB,focusstack,next"
          "${mod}+SHIFT,TAB,focusstack,previous"
          "${mod},o,toggleoverview,"

          # Focus / Movement
          "${mod},h,focusdir,left"
          "${mod},l,focusdir,right"
          "${mod},j,focusdir,down"
          "${mod},k,focusdir,up"

          "${mod}+CTRL,h,exchange_client,left"
          "${mod}+CTRL,l,exchange_client,right"
          "${mod}+CTRL,j,exchange_client,down"
          "${mod}+CTRL,k,exchange_client,up"
          "${mod}+CTRL+SHIFT,H,tagmon,left"
          "${mod}+CTRL+SHIFT,L,tagmon,right"
          "${mod}+CTRL+SHIFT,J,tagmon,down"
          "${mod}+CTRL+SHIFT,K,tagmon,up"

          # Super binds
          "${mod}+CTRL,r,reload_config"
          "SUPER+SHIFT,S,spawn,noctalia msg screenshot-region"

          # Media keys
          "none,XF86AudioRaiseVolume,spawn,wpctl set-volume @DEFAULT_AUDIO_SINK@ 2%+ -l 1.0"
          "none,XF86AudioLowerVolume,spawn,wpctl set-volume @DEFAULT_AUDIO_SINK@ 2%-"
          "none,XF86AudioMute,spawn,wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"
          "none,XF86AudioMicMute,spawn,wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"
          "none,XF86AudioPlay,spawn,playerctl play-pause"
          "none,XF86AudioStop,spawn,playerctl stop"
          "none,XF86AudioPrev,spawn,playerctl previous"
          "none,XF86AudioNext,spawn,playerctl next"
        ];
      };
    };
  };
}

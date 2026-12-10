{ config, pkgs, ... }:
{
  programs.hyprshot = {
    enable = true;
    saveLocation = "$HOME/screenshots";
  };

  services.flameshot.enable = true;

  home.packages = [
    # flameshot can't autodetect the monitor on wayland, so ask hyprland
    (pkgs.writeShellApplication {
      name = "flameshot-here";
      runtimeInputs = [
        config.services.flameshot.package
        pkgs.jq
      ];
      text = ''
        monitor=$(hyprctl monitors -j | jq 'map(.focused) | index(true)')
        flameshot screen --number "$monitor" --edit
      '';
    })
  ];

  # walker's fade-out would otherwise end up in the capture
  wayland.windowManager.hyprland.settings.layer_rule = [
    {
      match.namespace = "walker";
      no_anim = true;
    }
  ];

  # from flameshot's docs/UsageHyprlandSwayWlroots.md
  wayland.windowManager.hyprland.settings.window_rule = [
    {
      match.class = "flameshot";
      no_anim = true;
      pin = true;
      float = true;
      decorate = false;
      no_blur = true;
      no_shadow = true;
    }
    {
      match = {
        class = "flameshot";
        title = "flameshot";
      };
      move = [
        0
        0
      ];
    }
    {
      match = {
        class = "flameshot";
        title = "flameshot-pin";
      };
      move = [
        "cursor_x-(window_w*0.5)"
        "cursor_y-(window_h*0.5)"
      ];
    }
  ];
}

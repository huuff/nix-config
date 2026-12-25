{
  config,
  pkgs,
  nur,
  ...
}:
let
  firefox-addons = pkgs.nur.repos.rycee.firefox-addons;
in
{
  nixpkgs.overlays = [ nur.overlays.default ];

  programs.firefox = {
    enable = true;
    configPath = "${config.xdg.configHome}/mozilla/firefox";
    profiles = {
      default = {
        id = 0;
        isDefault = true;

        search = {
          default = "ddg";
          force = true;
        };

        extensions.packages =
          with firefox-addons;
          [
            ublock-origin
            leechblock-ng
            decentraleyes
            languagetool
            privacy-badger
            wallabagger
            darkreader
            onepassword-password-manager
            istilldontcareaboutcookies
            youtube-no-translation
            multi-account-containers
          ]
          ++ [
            # TODO: WTF! home-manager doesn't pick this! it's driving me crazy
            # I use it for CSS testing
            (buildFirefoxXpiAddon {
              pname = "toggle-dark-mode";
              version = "1.0.1";
              addonId = "{6bd40d01-481e-451f-9582-22bde8083fe3}";
              url = "https://addons.mozilla.org/firefox/downloads/file/3855828/toggle_dark_mode-1.0.1.xpi";
              sha256 = "sha256-MK+968kQz5ynKqUxgZMS5mf+5nZqobMATu42JAxV4qc=";
              meta = {
                homepage = "https://addons.mozilla.org/en-US/firefox/addon/toggle-dark-mode/";
                description = "Toggle the content’s color scheme between preferring light or dark (or inheriting)";
                license = pkgs.lib.licenses.wtfpl;
              };
            })
            # signed unlisted on AMO, so it's fetched from the GitHub release
            (buildFirefoxXpiAddon {
              pname = "vibelock";
              version = "0.1.0";
              addonId = "vibelock@vibelock.invalid";
              url = "https://github.com/huuff/vibelock/releases/download/v0.1.0/c233fabc3b61410e9c9a-0.1.0.xpi";
              sha256 = "sha256-YrOH1VsEBQ8TfWZ71xMLQ5fiFQPktANjLcQKqykHfT8=";
              meta = {
                homepage = "https://github.com/huuff/vibelock";
                description = "Blocks the websites on your Blocklist";
              };
            })
          ];
      };
    };
  };

}

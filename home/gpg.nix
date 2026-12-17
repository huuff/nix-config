{ pkgs, ... }:
{
  programs.gpg = {
    enable = true;
    package = pkgs.gnupg_25_experimental;
  };

  services.gpg-agent = {
    enable = true;
    defaultCacheTtl = 3600;
    maxCacheTtl = 3600;
    pinentry.package = pkgs.pinentry-curses;

    # Let keyloader preset passphrases in the agent cache.
    extraConfig = "allow-preset-passphrase";
  };
}

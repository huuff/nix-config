{ pkgs, ... }:
{
  programs.chromium = {
    enable = true;
    extensions = [
      { id = "cjpalhdlnbpafiamejdnhcphjbkeiagm"; } # ublock origin
      { id = "aeblfdkhhhdcdjpifhhbdiojplfjncoa"; } # 1password
      { id = "jdkknkkbebbapilgoeccciglkfbmbnfm"; } # apollo client devtools
      { id = "ahfhijdlegdabablpippeagghigmibma"; } # web vitals
      { id = "blaaajhemilngeeffpbfkdjjoefldkok"; } # leechblock
      {
        # self-signed crx; the id comes from its key
        id = "icndlfemhpofkcmadfpjihlocdimcenh";
        version = "0.1.0";
        crxPath = pkgs.fetchurl {
          url = "https://github.com/huuff/vibelock/releases/download/v0.1.0/vibelock-0.1.0.crx";
          hash = "sha256-g8qnoPhf9H1iAug+sXyBon0xsJZ+83m/KX34qF1aEdc=";
        };
      }
    ];
  };

}

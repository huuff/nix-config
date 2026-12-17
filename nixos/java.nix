{ pkgs, ... }:
{
  environment.systemPackages = [ pkgs.jdk17 ];
}

{ buildNpmPackage, src }:
buildNpmPackage {
  pname = "playwright-cli";
  version = "0.1.25";
  inherit src;
  npmDepsHash = "sha256-sewzAMYMgoJTIwK/Jlejhlxh3dyozlAzfD2czioCWAo=";
  dontNpmBuild = true;
}

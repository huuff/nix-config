# OpenDesign daemon (`od`) and web frontend, built from the upstream release tarball.
# To update: bump opendesign-src in flake.nix, set both hashes to lib.fakeHash, rebuild.
{
  pkgs,
  daemonPkgs,
  source,
}:
let
  inherit (pkgs) lib;
  inherit (lib.importJSON "${source}/package.json") version;

  daemonPnpmDepsHash = "sha256-gzsyDbw8f/QTWxuPUcN4O5hPSr+1dd/sXww6QCLLwHI=";
  webPnpmDepsHash = "sha256-638SbBQvcnv5EphG0ADpdoOQ1J/6H2QbHH+YWWJalCc=";

  # Listed in build order.
  daemonWorkspacePaths = [
    "packages/release"
    "packages/platform"
    "packages/contracts"
    "packages/registry-protocol"
    "packages/agui-adapter"
    "packages/plugin-runtime"
    "packages/sidecar-proto"
    "packages/launcher-proto"
    "packages/sidecar"
    "packages/diagnostics"
    "apps/daemon"
  ];

  webWorkspacePaths = [
    "packages/release"
    "packages/components"
    "packages/contracts"
    "packages/host"
    "packages/platform"
    "packages/sidecar-proto"
    "packages/sidecar"
    "apps/web"
  ];

  lockFiles = [
    "package.json"
    "pnpm-lock.yaml"
    "pnpm-workspace.yaml"
  ];

  # Keeps only the given paths, so unrelated upstream changes do not rebuild.
  filterSource =
    includePaths:
    lib.cleanSourceWith {
      src = source;
      filter =
        path: type:
        let
          rel = lib.removePrefix (toString source + "/") (toString path);
          matches =
            includePath:
            rel == includePath
            || lib.hasPrefix (includePath + "/") rel
            || (type == "directory" && lib.hasPrefix (rel + "/") includePath);
        in
        builtins.any matches includePaths;
    };

  manifestsOf = map (workspacePath: "${workspacePath}/package.json");

  # Upstream's engines.pnpm rejects the nixpkgs version.
  pnpm_10 = pkgs.pnpm_10.overrideAttrs (_old: rec {
    version = "10.33.2";
    src = pkgs.fetchurl {
      url = "https://registry.npmjs.org/pnpm/-/pnpm-${version}.tgz";
      hash = "sha256-envPE9f2zrOUbAOXg3PZm+n94cr8MAC9/tTE95EWdhA=";
    };
  });
in
{
  daemon =
    assert lib.assertMsg (
      daemonPkgs.nodejs_24.version == "24.18.0"
    ) "OpenDesign daemon requires Node.js 24.18.0, got ${daemonPkgs.nodejs_24.version}";
    pkgs.callPackage ./daemon.nix {
      inherit pnpm_10 version;
      nodejs = daemonPkgs.nodejs_24;
      # better-sqlite3 must link against the glibc of the Node that loads it.
      inherit (daemonPkgs) stdenv;
      src = filterSource (
        lockFiles
        ++ [
          "assets"
          "plugins"
          "skills"
          "design-systems"
          "design-templates"
          "craft"
          "prompt-templates"
        ]
        ++ daemonWorkspacePaths
      );
      pnpmDepsSrc = filterSource (lockFiles ++ manifestsOf daemonWorkspacePaths);
      pnpmDepsHash = daemonPnpmDepsHash;
      workspacePaths = daemonWorkspacePaths;
    };

  web = pkgs.callPackage ./web.nix {
    inherit pnpm_10 version;
    nodejs = pkgs.nodejs_24;
    src = filterSource (
      lockFiles
      ++ [
        # A test that the web build type-checks imports this manifest.
        "plugins/_official/scenarios/od-new-generation/open-design.json"
      ]
      ++ webWorkspacePaths
    );
    pnpmDepsSrc = filterSource (lockFiles ++ manifestsOf webWorkspacePaths);
    pnpmDepsHash = webPnpmDepsHash;
    workspacePaths = webWorkspacePaths;
  };
}

{
  lib,
  stdenv,
  nodejs,
  pnpm_10,
  version,
  fetchPnpmDeps,
  pnpmConfigHook,
  src,
  pnpmDepsSrc,
  pnpmDepsHash,
  workspacePaths,
}:
let
  pnpmWorkspaces = map (workspacePath: "./${workspacePath}") workspacePaths;
  dependencyPaths = lib.remove "apps/web" workspacePaths;
in
stdenv.mkDerivation (finalAttrs: {
  pname = "open-design-web";
  inherit version src pnpmWorkspaces;

  nativeBuildInputs = [
    nodejs
    pnpm_10
    pnpmConfigHook
  ];

  pnpmDeps = fetchPnpmDeps {
    inherit (finalAttrs) pname version;
    inherit pnpmWorkspaces;
    src = pnpmDepsSrc;
    hash = pnpmDepsHash;
    pnpm = pnpm_10;
    fetcherVersion = 3;
  };

  env = {
    NODE_ENV = "production";
    # Empty so the bundle uses relative URLs; whatever serves it must proxy to the daemon.
    OD_DAEMON_URL = "";
  };

  buildPhase = ''
    runHook preBuild

    for target in ${lib.escapeShellArgs dependencyPaths}; do
      pnpm --dir "$target" run --if-present build
    done
    pnpm --filter @open-design/web run build

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    mkdir --parents $out
    cp --recursive apps/web/out/. $out/

    runHook postInstall
  '';

  passthru = {
    inherit nodejs;
    inherit (finalAttrs) pnpmDeps;
  };

  meta = {
    description = "OpenDesign web frontend (static export)";
    homepage = "https://github.com/nexu-io/open-design";
    license = lib.licenses.asl20;
    platforms = lib.platforms.linux;
  };
})

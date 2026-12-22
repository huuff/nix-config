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
  makeWrapper,
  python3,
  gnumake,
  pkg-config,
}:
let
  pnpmWorkspaces = map (workspacePath: "./${workspacePath}") workspacePaths;
in
stdenv.mkDerivation (finalAttrs: {
  pname = "open-design-daemon";
  inherit version src pnpmWorkspaces;

  nativeBuildInputs = [
    nodejs
    pnpm_10
    pnpmConfigHook
    makeWrapper
    # node-gyp toolchain for better-sqlite3
    python3
    gnumake
    pkg-config
  ];

  pnpmDeps = fetchPnpmDeps {
    inherit (finalAttrs) pname version;
    inherit pnpmWorkspaces;
    src = pnpmDepsSrc;
    hash = pnpmDepsHash;
    pnpm = pnpm_10;
    fetcherVersion = 3;
  };

  env.NODE_ENV = "production";

  # better-sqlite3 has no Node 24 prebuild, and `pnpm rebuild` can silently no-op.
  buildPhase = ''
    runHook preBuild

    export npm_config_nodedir=${nodejs}
    export npm_config_build_from_source=true
    export PATH="${nodejs}/lib/node_modules/npm/bin/node-gyp-bin:$PATH"

    sqliteDir=$(find node_modules/.pnpm -mindepth 2 -maxdepth 4 \
      -type d -path '*/better-sqlite3@*/node_modules/better-sqlite3' \
      -print -quit)
    if [ -z "$sqliteDir" ]; then
      echo "better-sqlite3 not found under node_modules/.pnpm" >&2
      exit 1
    fi
    ( cd "$sqliteDir" && node-gyp rebuild --release --build-from-source )
    if [ ! -f "$sqliteDir/build/Release/better_sqlite3.node" ]; then
      echo "better_sqlite3.node was not built" >&2
      exit 1
    fi

    for target in ${lib.escapeShellArgs workspacePaths}; do
      pnpm --dir "$target" run --if-present build
    done

    runHook postBuild
  '';

  # pnpm links workspace siblings by relative path, so the whole tree is installed.
  installPhase = ''
    runHook preInstall

    mkdir --parents $out/lib/open-design $out/bin
    cp --recursive . $out/lib/open-design/

    for target in ${lib.escapeShellArgs workspacePaths}; do
      find "$out/lib/open-design/$target" -mindepth 1 -maxdepth 1 \
        ! -name dist \
        ! -name bin \
        ! -name node_modules \
        ! -name package.json \
        -exec rm --recursive --force {} +
    done

    # Root devDependencies link to workspaces that are filtered out of src.
    find $out/lib/open-design/node_modules -maxdepth 2 -xtype l -delete

    chmod +x $out/lib/open-design/apps/daemon/dist/cli.js
    makeWrapper ${lib.getExe nodejs} $out/bin/od \
      --add-flags $out/lib/open-design/apps/daemon/dist/cli.js \
      --set NODE_ENV production

    runHook postInstall
  '';

  passthru = {
    inherit nodejs;
    inherit (finalAttrs) pnpmDeps;
  };

  meta = {
    description = "OpenDesign daemon and `od` CLI";
    homepage = "https://github.com/nexu-io/open-design";
    license = lib.licenses.asl20;
    mainProgram = "od";
    platforms = lib.platforms.linux;
  };
})

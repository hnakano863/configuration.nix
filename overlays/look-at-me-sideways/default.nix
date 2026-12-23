{ buildNpmPackage
, fetchFromGitHub
, lib
}:

buildNpmPackage (finalAttrs: {
  pname = "@looker/look-at-me-sideways";
  version = "6.0.1";

  src = fetchFromGitHub {
    owner = "looker-open-source";
    repo = "look-at-me-sideways";
    rev = "c024138f00976cdc9f46c67ebc7cfed23494be2d";
    hash = "sha256-6+N/xD3/LM4uA86oevfMHqeY9jCKK0z04ypY1eBwvG0=";
  };

  npmDepsHash = "sha256-SQweamxuG8hx7AAKlzY+zQ9yktCAVDiqxQzk6G5kOnw=";

  dontNpmBuild = true;

  meta = with lib; {
    description = "Look at me sideways";
    mainProgram = "lams";
    license = licenses.mit;
  };
})

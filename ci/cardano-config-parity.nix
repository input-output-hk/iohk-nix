# Compare mkEnvelope with the pinned cardano-config migrate executable.
# Build by path so users of the flake do not need the fetch-closure feature.
#
#   nix --extra-experimental-features fetch-closure build --no-link -f ci/cardano-config-parity.nix
{iohk-nix ? import ../. {}}: let
  # When updating the schema pin, find the matching revision on
  # https://ci.iog.io/jobset/IntersectMBO-cardano-config/main and copy the
  # out path of x86_64-linux.packages.cardano-config-exe. Multiple commits
  # can share a version number before a release.
  # https://ci.iog.io/build/179061
  hydraRev = "2ba6b29eeaa7824f27d2e95f4a40f2565d2ec166";
  cardanoConfigExe = builtins.fetchClosure {
    fromStore = "https://cache.iog.io";
    fromPath = /nix/store/bbs603zqmhm0danfnkfx6dg44h1r226i-cardano-config-exe-cardano-config-4.0.0.0;
    inputAddressed = true;
  };

  source = (builtins.fromJSON (builtins.readFile ../flake.lock)).nodes."cardano-config";
  sourceTag = source.original.ref;
  exeName = builtins.substring 33 (-1) (baseNameOf cardanoConfigExe);
in
  assert source.locked.rev == hydraRev
    || throw "cardano-config parity: update hydraRev and fromPath for the locked schema revision ${source.locked.rev}";
  assert exeName == "cardano-config-exe-${sourceTag}"
    || throw "cardano-config parity: Hydra binary ${exeName} does not match ${sourceTag}";
  iohk-nix.cardanoLib.mkConfigParity cardanoConfigExe iohk-nix.cardanoLib.parityTargets

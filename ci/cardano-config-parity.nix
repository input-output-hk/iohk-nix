# Compare mkEnvelope with the pinned cardano-config migrate executable.
# Build by path so users of the flake do not need the fetch-closure feature.
#
#   nix --extra-experimental-features fetch-closure build --no-link -f ci/cardano-config-parity.nix
{iohk-nix ? import ../. {}}: let
  # When updating the schema pin, find the matching revision on
  # https://ci.iog.io/jobset/IntersectMBO-cardano-config/main and copy the
  # out path of x86_64-linux.packages.cardano-config-exe. Multiple commits
  # can share a version number before a release.
  # https://ci.iog.io/build/66933
  hydraRev = "3d42f24c42ab9778cb76a64fd7d26587513c18a3";
  cardanoConfigExe = builtins.fetchClosure {
    fromStore = "https://cache.iog.io";
    fromPath = /nix/store/lzsw40fyy76gr4d9ka09ph6fzxzvkndg-cardano-config-exe-cardano-config-3.0.0.0;
    inputAddressed = true;
  };

  source = (builtins.fromJSON (builtins.readFile ../flake.lock)).nodes."cardano-config";
  # Until the release tag exists, check the development build's version too.
  sourceTag = source.original.ref or "cardano-config-3.0.0.0";
  exeName = builtins.substring 33 (-1) (baseNameOf cardanoConfigExe);
in
  assert source.locked.rev == hydraRev
    || throw "cardano-config parity: update hydraRev and fromPath for the locked schema revision ${source.locked.rev}";
  assert exeName == "cardano-config-exe-${sourceTag}"
    || throw "cardano-config parity: Hydra binary ${exeName} does not match ${sourceTag}";
  iohk-nix.cardanoLib.mkConfigParity cardanoConfigExe iohk-nix.cardanoLib.parityTargets

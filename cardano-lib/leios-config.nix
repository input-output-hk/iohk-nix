##########################################################
###############            Leios           ###############
############### Cardano Node Configuration ###############
##########################################################
{
  ##### Locations #####

  ByronGenesisFile = ./leios + "/byron-genesis.json";
  ByronGenesisHash = "b94bef7ee06d12bc00d7cd0de3f456dc112d93d3a5446fbe656feef3d320f011";
  ConwayGenesisFile = ./leios + "/conway-genesis.json";
  ConwayGenesisHash = "78b7bfd675ae7c9839bc7bd21abd904c4fbbac0dede2cb53eefcdcf280961e6e";
  ShelleyGenesisFile = ./leios + "/shelley-genesis.json";
  ShelleyGenesisHash = "58871f6880daafd25c786bb39cf837d44ea7f51947684e8740dc1b6cd94a8fec";
  AlonzoGenesisFile = ./leios + "/alonzo-genesis.json";
  AlonzoGenesisHash = "a0f11e3609a551b5f6cb8feeeea30cb5b70839ec9dffcd726a5323a1e3f3b12a";
  DijkstraGenesisFile = ./leios + "/dijkstra-genesis.json";
  DijkstraGenesisHash = "9b64ab35e5d86db3b367cb30e95fa8833f9392dd3eecd3039da07d8d3e247b7e";

  ### Core protocol parameters #####

  # Dropped from the enveloped config, and nothing reads it from the legacy
  # config either.  Kept for now.  See mainnet-config.nix.
  Protocol = "Cardano";

  RequiresNetworkMagic = "RequiresMagic";

  ExperimentalHardForksEnabled = true;
  ExperimentalProtocolsEnabled = true;
  TestShelleyHardForkAtEpoch = 0;
  TestAllegraHardForkAtEpoch = 0;
  TestAlonzoHardForkAtEpoch = 0;
  TestMaryHardForkAtEpoch = 0;
  TestBabbageHardForkAtEpoch = 0;
  TestConwayHardForkAtEpoch = 0;
  TestDijkstraHardForkAtEpoch = 0;

  # The consensus mode.  If set to "GenesisMode", a path to a peer snapshot
  # file will need to be declared in the p2p topology file under key
  # `peerSnapshotFile`.  A `CheckpointsFile` and corresponding
  # `CheckpointsFileHash` is not required for leios.
  ConsensusMode = "GenesisMode";

  # Match Dijkstra's threshold for GenesisMode sync on a small testnet.
  # The default requires five active big ledger peers.
  MinBigLedgerPeersForTrustedState = 3;

  # Default Ledger Configuration
  # Additional configuration options can be found at:
  # https://ouroboros-consensus.cardano.intersectmbo.org/docs/for-developers/utxo-hd/migrating
  LedgerDB = {
    # When querying the store for a big range of UTxOs (such as with
    # QueryUTxOByAddress), the store will be read in batches of this size.
    QueryBatchSize = 100000;

    # The backend can either be in memory with `V2InMemory` or on disk with
    # `V2LSM`.
    Backend = "V2InMemory";

    # Derived from the security parameter, see snapshot-policy.nix.  Instead of
    # an object a predefined policy can be selected by name, e.g.
    # `Snapshots = "Mithril";`.
    #
    # A minimum duration between snapshots, in seconds, used to avoid excessive
    # snapshots while syncing.  Defaults to 10 minutes.
    # Snapshots.RateLimit = 600;
    Snapshots = import ./snapshot-policy.nix ./leios/shelley-genesis.json;
  };

  ##### Update system parameters #####

  LastKnownBlockVersion-Major = 3;
  LastKnownBlockVersion-Minor = 1;
  LastKnownBlockVersion-Alt = 0;

  # Leios tracer customizations.
  TraceOptions = {
    # Set the default logging to machine format.
    "" = {
      backends = [
        "EKGBackend"
        "Forwarder"
        "PrometheusSimple suffix 127.0.0.1 12798"
        "Stdout MachineFormat"
      ];
      detail = "DNormal";
      severity = "Notice";
    };

    "ChainDB.AddBlockEvent.AddedToCurrentChain" = {
      detail = "DDetailed";
    };

    "ChainDB.AddBlockEvent.SwitchedToAFork" = {
      detail = "DDetailed";
    };

    "Leios" = {
      severity = "Info";
    };

    "Leios.VoteState.VoteAdded" = {
      severity = "Debug";
    };

    "LeiosDB" = {
      severity = "Debug";
    };

    "LeiosFetch.Client" = {
      severity = "Debug";
    };

    "LeiosFetch.Remote" = {
      severity = "Notice";
    };

    "LeiosFetch.Server" = {
      severity = "Debug";
    };

    "LeiosNotify.Remote" = {
      severity = "Notice";
    };

    # Enables the Diffusion dashboard's peer announcement relay rate and
    # per-EB fan-in panels.
    "LeiosNotify.Remote.Receive.BlockAnnouncement" = {
      severity = "Debug";
    };
  };

  # Leios network configuration customizations
  #
  # Sets the budget shared among all peers, defaulting to 250.
  # Set it to 0 to turn scheduling off.
  EgressBudgetMbps = 250;

  # Leios adaptive endorsements -- off by default.
  # When enabled, block producers scale down the endorser blocks they forge if
  # recent announcements lose their quorum margin. The margin is the stake that
  # voted on any recent announcement minus the quorum threshold, so the
  # controller works the same whether 97% or 80% of the stake votes, with no
  # target to pick.
  LeiosAdaptiveEndorsements.Enabled = true;

  # Prepare blocks one slot ahead. Set to false to disable preparation.
  PreparedForging = true;

  # Prefer Tx submission logic v2 for leios
  TxSubmissionLogicVersion = "TxSubmissionLogicV2";
}

##########################################################
###############          Mainnet           ###############
############### Cardano Node Configuration ###############
##########################################################

{
  ##### Locations #####

  ByronGenesisFile = ./mainnet + "/byron-genesis.json";
  ByronGenesisHash = "5f20df933584822601f9e3f8c024eb5eb252fe8cefb24d1317dc3d432e940ebb";
  ConwayGenesisFile = ./mainnet + "/conway-genesis.json";
  ConwayGenesisHash = "15a199f895e461ec0ffc6dd4e4028af28a492ab4e806d39cb674c88f7643ef62";
  ShelleyGenesisFile = ./mainnet + "/shelley-genesis.json";
  ShelleyGenesisHash = "1a3be38bcbb7911969283716ad7aa550250226b76a61fc51cc9a9a35d9276d81";
  AlonzoGenesisFile = ./mainnet + "/alonzo-genesis.json";
  AlonzoGenesisHash = "7e94a15f55d1e82d10f09203fa1d40f8eede58fd8066542cf6566008068ed874";
  DijkstraGenesisFile = ./mainnet + "/dijkstra-genesis.json";
  DijkstraGenesisHash = "079b78337d60d2a6b384fda58d1a5bf30582996ffb1f40b75a9d346b6ce654b2";
  CheckpointsFile = ./mainnet + "/checkpoints.json";
  CheckpointsFileHash = "3e6dee5bae7acc6d870187e72674b37c929be8c66e62a552cf6a876b1af31ade";

  ##### Core protocol parameters #####

  # Vestigial.  cardano-config lists it in `removedFields`, so it is dropped
  # from the enveloped config, and POM reads it `.:?` defaulting to Cardano, so
  # a legacy config without it parses too.  db-sync was the one reader that
  # required it and it now reads an envelope, so nothing needs this key.  Kept
  # only so that this series changes the shape of the published configs without
  # changing their content.  Drop with the legacy config.  Contrast
  # `LastKnownBlockVersion-*` below, which POM does require.
  Protocol = "Cardano";

  # The mainnet does not include the network magic into addresses. Testnets do.
  RequiresNetworkMagic = "RequiresNoMagic";

  # The consensus mode.  If set to "GenesisMode", the `CheckpointsFile` and
  # `CheckpointsFileHash` values above will be used and a path to a peer
  # snapshot file will need to be declared in the p2p topology file under key
  # `peerSnapshotFile`.
  ConsensusMode = "GenesisMode";

  # Mempool timeout parameters must be either all set or all unset.
  # When unset cardano-node will use default values.
  # Default example values are:
  # MempoolTimeoutSoft = 1.0;
  # MempoolTimeoutHard = 1.5;
  # MempoolTimeoutCapacity = 5.0;

  # Peer Sharing Mode, Network Deadline and Sync Target Configuration
  # To avoid config drift these will use ouroboros-network defaults which may change over time.
  # The values shown below are examples.
  #
  # MinBigLedgerPeersForTrustedState = 5;
  # SyncTargetNumberOfActiveBigLedgerPeers = 30;
  # SyncTargetNumberOfActivePeers = 5;
  # SyncTargetNumberOfEstablishedBigLedgerPeers = 40;
  # SyncTargetNumberOfEstablishedPeers = 10;
  # SyncTargetNumberOfKnownBigLedgerPeers = 100;
  # SyncTargetNumberOfKnownPeers = 150;
  # SyncTargetNumberOfRootPeers = 0;
  # TargetNumberOfActiveBigLedgerPeers = 5;
  # TargetNumberOfActivePeers = 20;
  # TargetNumberOfEstablishedBigLedgerPeers = 10;
  # TargetNumberOfEstablishedPeers = 30;
  # TargetNumberOfKnownBigLedgerPeers = 15;
  #
  # Additionally, as of ouroboros-network `0.22.2` with cardano-node `10.6.0`,
  # the following three node config parameters which previously required
  # explicit configuration depending on whether the node is a forger are now
  # handled automatically.
  #
  # PeerSharing: false for forgers, true for non-forgers
  # TargetNumberOfKnownPeers: set according to forging status
  # TargetNumberOfRootPeers: set according to forging status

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
    Snapshots = import ./snapshot-policy.nix ./mainnet/shelley-genesis.json;
  };

  # Environment customized tracing options
  TraceOptions.Mempool.severity = "Silence";

  ##### Update system parameters #####

  # This protocol version number gets used by block producing nodes as part
  # part of the system for agreeing on and synchronising protocol updates.
  #
  # cardano-config drops these three, so they are absent from the enveloped
  # config and the Byron supported protocol version comes from consensus
  # defaults instead.  Kept because POM reads all three with `.:`, so a legacy
  # config missing any of them fails to parse.  Drop with the legacy config.
  LastKnownBlockVersion-Major = 3;
  LastKnownBlockVersion-Minor = 0;
  LastKnownBlockVersion-Alt = 0;
}

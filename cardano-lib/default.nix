# `cardanoConfigSrc` is the IntersectMBO/cardano-config source, supplying the
# JSON schemas the enveloped node config is built from.  Optional so the
# non-flake entry point keeps working: only the envelope attributes need it,
# and they fail only when evaluated.  The throw below names them.
{
  lib,
  writeText,
  runCommand,
  jq,
  yajsv,
  diffutils,
  cardanoConfigSrc ? null,
}:
let
  inherit (builtins)
    attrNames
    filter
    fromJSON
    readFile
    toFile
    toJSON
    ;
  inherit (lib)
    filterAttrs
    flip
    forEach
    listToAttrs
    mapAttrs
    mapAttrsToList
    optionalAttrs
    optionalString
    partition
    pipe
    recursiveUpdate
    ;

  envelope =
    if cardanoConfigSrc == null then
      throw (
        "cardanoLib: `cardanoConfigSrc`, the IntersectMBO/cardano-config source, was"
        + " not supplied.  It is needed by mkEnvelope, propertyToSection,"
        + " nodeConfigEnveloped, mkConfigLint, mkConfigDrift and mkConfigSchema, and"
        + " by mkConfigHtml for any environment on the enveloped dialect, which is"
        + " the default.  The legacy nodeConfig and everything derived from it, such"
        + " as dbSyncConfig and explorerConfig, work without it."
      )
    else
      import ./envelope.nix { inherit lib cardanoConfigSrc; };

  # As of node 10.6.0 only p2p networking mode is available.
  mkEdgeTopologyP2P =
    {
      edgeNodes ? [
        {
          addr = "127.0.0.1";
          port = 3001;
        }
      ],
      bootstrapPeers ? null,
      useLedgerAfterSlot ? 0,
      peerSnapshotFile ? null,
    }:
    let
      mkPublicRootsAccessPoints = map (edgeNode: {
        address = edgeNode.addr;
        port = edgeNode.port;
      }) edgeNodes;
      topology = {
        # If bootstrapPeers is null, publicRoots will consist of edgeNodes and useLedgerAfterSlot will be respected.
        # If bootstrapPeers is not null, any value of useLedgerAfter slot other than -1 will use ledger peers once
        # the chain is at the tip.
        inherit bootstrapPeers useLedgerAfterSlot;

        localRoots = [
          {
            accessPoints = [ ];
            advertise = false;
            valency = 1;
            trustable = false;
          }
        ];

        publicRoots = [
          {
            accessPoints = if bootstrapPeers == null then mkPublicRootsAccessPoints else [ ];
            advertise = false;
          }
        ];
      }
      // optionalAttrs (!(isNull peerSnapshotFile)) {
        inherit peerSnapshotFile;
      };
    in
    toFile "topology.json" (toJSON topology);

  mkTopology =
    env:
    mkEdgeTopologyP2P {
      inherit (env) edgeNodes;

      # If an address is provided without a port or a port set to null within
      # the attrs, the address will be interpreted as an SRV record.
      bootstrapPeers = map (
        e: { address = e.addr; } // optionalAttrs (e ? port && e.port != null) { inherit (e) port; }
      ) env.edgeNodes;

      useLedgerAfterSlot = env.useLedgerAfterSlot;

      # Genesis mode is now default for preview and preprod as of node 10.5.0.
      #
      # As of node 10.5.0, the peer snapshot file can be added to the
      # topology file with a relative path to itself making the packaging
      # cleaner.
      #
      # As of node 10.6.0, the peer snapshot file can be added to the
      # topology file and not be fatal if missing while in PraosMode.
      #
      # Given that the peer snapshot file will be required as soon as genesis
      # mode is default, and migration to genesis mode for all networks is
      # coming soon, the snapshot will be declared in all network topologies
      # which also makes genesis testing a bit easier.
      peerSnapshotFile = "${env.name}-peer-snapshot.json";
    };

  defaultLogConfig = import ./generic-log-config.nix;
  logConfigWithoutLeios = defaultLogConfig // {
    TraceOptions = filterAttrs (ns: _: !(lib.hasPrefix "Leios" ns)) defaultLogConfig.TraceOptions;
  };
  defaultExplorerLogConfig = import ./explorer-log-config.nix;
  defaultSubmitApiConfig = import ./generic-submit-api-config.nix;
  defaultTracerConfig = import ./generic-tracer-config.nix;

  mkExplorerConfig =
    name: nodeConfig:
    filterAttrs (k: v: v != null) {
      NetworkName = name;
      inherit (nodeConfig) RequiresNetworkMagic;
      NodeConfigFile = "${toFile "config-${toString name}.json" (toJSON nodeConfig)}";
    };

  mkDbSyncConfig =
    name: nodeConfig: dbSyncConfig:
    mkExplorerConfig name nodeConfig
    // defaultExplorerLogConfig
    // {
      # dbsync config not part of node config
      EnableFutureGenesis = dbSyncConfig.enableFutureGenesis or false;
    };

  mkMithrilSignerConfig =
    name: env:
    {
      network = name;
      network_magic = (fromJSON (readFile env.networkConfig.ShelleyGenesisFile)).networkMagic;
      run_interval = 60000;
      store_retention_limit = 5;
    }
    // optionalAttrs (env ? mithrilAggregatorEndpointUrl) {
      aggregator_endpoint = env.mithrilAggregatorEndpointUrl;
      era_reader_adapter_type = "cardano-chain";
      era_reader_adapter_params = toJSON env.mithrilEraReaderParams;
      genesis_verification_key = env.mithrilGenesisVerificationKey;
    };

  mkProxyTopology =
    relay:
    writeText "proxy-topology-file" ''
      wallet:
        relays: [[{ host: ${relay} }]]
    '';

  # Node 11.3 rejects format 5 envelopes. Networks on a separate node
  # release, such as the Leios prototype, set their own minimum below.
  minNodeVersion = {
    MinNodeVersion = "12.0.0";
  };

  environments =
    mapAttrs
      (
        name: env:
        {
          inherit name;
          # Dijkstra runs 11.2 until its respin and lacks these namespaces.
          # The Leios prototype supplies its own tracing settings.
          nodeConfig = recursiveUpdate
            (if builtins.elem name [ "dijkstra" "leios" ] then logConfigWithoutLeios else defaultLogConfig)
            env.networkConfig;

          # The same config in the cardano-config envelope.
          nodeConfigEnveloped = envelope.mkEnvelope environments.${name}.nodeConfig;

          # Which dialect `mkConfigHtml` publishes as `<env>-config.json`.  One file
          # per environment, never both.  Override per environment in the definitions
          # below with `configFormat = "legacy";`.
          #
          # The names match the node's own `ConfigurationDialect`: `legacy` is the
          # flat, pre-cardano-config form both parsers read, `enveloped` is the
          # cardano-config envelope only cardano-config reads.
          #
          # Only affects the published node config.  `dbSyncConfig` and
          # `explorerConfig` embed their own copy of the legacy `nodeConfig`, so they are
          # unaffected either way.
          #
          # Given an envelope the node skips its own POM parser and resolves with
          # cardano-config alone, so the envelope inherits whatever that adapter does
          # not map.
          #
          # **Enveloping therefore requires a node whose adapter maps
          # `CheckpointsFile`.** An older one given an enveloped config that sets it
          # resolves the checkpoints configuration to empty, silently.
          # `minNodeVersion` is the contract that says which nodes are safe.
          #
          # Byron supported-protocol-version still becomes a fixed 1/0/0 on this path,
          # since cardano-config does not model LastKnownBlockVersion-*.  Deliberate
          # upstream, and it applies to every enveloped environment.
          configFormat = env.configFormat or "enveloped";
          tracerConfig = defaultTracerConfig // {
            inherit (fromJSON (readFile ./${name}/shelley-genesis.json)) networkMagic;
          };
          # Cardano is the only consensus protocol still supported, so this is a
          # literal rather than a read of `networkConfig.Protocol`.  That key is
          # vestigial and absent from the enveloped config.  It stays in the legacy
          # config, which the node reads through its own POM parser, so reading it
          # here would couple this attribute to a key that goes once POM does.
          consensusProtocol = "Cardano";
          submitApiConfig = defaultSubmitApiConfig;
          dbSyncConfig = mkDbSyncConfig name environments.${name}.nodeConfig (env.extraDbSyncConfig or { });
          explorerConfig = mkExplorerConfig name environments.${name}.nodeConfig;
          mithrilSignerConfig = mkMithrilSignerConfig name env;
          peerSnapshot = fromJSON (readFile ./${name}/peer-snapshot.json);
        }
        // env
      )
      {
        mainnet = rec {
          useByronWallet = true;
          private = false;
          domain = "cardano-mainnet.iohk.io";
          relaysNew = "backbone.cardano.iog.io";
          explorerUrl = "https://explorer.cardano.org";
          smashUrl = "https://smash.cardano-mainnet.iohk.io";
          metadataUrl = "https://tokens.cardano.org";
          mithrilAggregatorEndpointUrl = "https://aggregator.release-mainnet.api.mithril.network/aggregator";
          mithrilAncillaryVerificationKey = "5b32332c37312c39362c3133332c34372c3235332c3232362c3133362c3233352c35372c3136342c3130362c3138362c322c32312c32392c3132302c3136332c38392c3132312c3137372c3133382c3230382c3133382c3231342c39392c35382c32322c302c35382c332c36395d";
          mithrilEraReaderParams = {
            address = "addr1qy72kwgm6kypyc5maw0h8mfagwag8wjnx6emgfnsnhqaml6gx7gg4tzplw9l32nsgclqax7stc4u6c5dn0ctljwscm2sqv0teg";
            verification_key = "5b31312c3133342c3231352c37362c3134312c3232302c3131312c3135342c36332c3233302c3131342c31322c38372c37342c39342c3137322c3133322c32372c39362c3138362c3132362c3137382c31392c3131342c33302c3234332c36342c3134312c3131302c38332c38362c31395d";
          };
          mithrilGenesisVerificationKey = "5b3139312c36362c3134302c3138352c3133382c31312c3233372c3230372c3235302c3134342c32372c322c3138382c33302c31322c38312c3135352c3230342c31302c3137392c37352c32332c3133382c3139362c3231372c352c31342c32302c35372c37392c33392c3137365d";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
            {
              addr = "backbone.mainnet.cardanofoundation.org";
              port = 3001;
            }
          ];
          edgePort = 3001;
          confKey = "mainnet_full";
          networkConfig = import ./mainnet-config.nix // minNodeVersion;
          useLedgerAfterSlot = 205372845;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };

        preprod = rec {
          useByronWallet = false;
          private = false;
          domain = "play.dev.cardano.org";
          relaysNew = "preprod-node.play.dev.cardano.org";
          explorerUrl = "https://preprod-explorer.play.dev.cardano.org";
          smashUrl = "https://preprod-smash.play.dev.cardano.org";
          metadataUrl = "https://metadata.play.dev.cardano.org";
          mithrilAggregatorEndpointUrl = "https://aggregator.release-preprod.api.mithril.network/aggregator";
          mithrilAncillaryVerificationKey = "5b3138392c3139322c3231362c3135302c3131342c3231362c3233372c3231302c34352c31382c32312c3139362c3230382c3234362c3134362c322c3235322c3234332c3235312c3139372c32382c3135372c3230342c3134352c33302c31342c3232382c3136382c3132392c38332c3133362c33365d";
          mithrilEraReaderParams = {
            address = "addr_test1qpkyv2ws0deszm67t840sdnruqgr492n80g3y96xw3p2ksk6suj5musy6w8lsg3yjd09cnpgctc2qh386rtxphxt248qr0npnx";
            verification_key = "5b35352c3232382c3134342c38372c3133382c3133362c34382c382c31342c3138372c38352c3134382c39372c3233322c3235352c3232392c33382c3234342c3234372c3230342c3139382c31332c33312c3232322c32352c3136342c35322c3130322c39312c3132302c3230382c3134375d";
          };
          mithrilGenesisVerificationKey = "5b3132372c37332c3132342c3136312c362c3133372c3133312c3231332c3230372c3131372c3139382c38352c3137362c3139392c3136322c3234312c36382c3132332c3131392c3134352c31332c3233322c3234332c34392c3232392c322c3234392c3230352c3230352c33392c3233352c34345d";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
          ];
          edgePort = 3001;
          networkConfig = import ./preprod-config.nix // minNodeVersion;
          useLedgerAfterSlot = 141350402;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };

        preview = rec {
          useByronWallet = false;
          private = false;
          domain = "play.dev.cardano.org";
          relaysNew = "preview-node.play.dev.cardano.org";
          explorerUrl = "https://preview-explorer.play.dev.cardano.org";
          smashUrl = "https://preview-smash.play.dev.cardano.org";
          metadataUrl = "https://metadata.play.dev.cardano.org";
          mithrilAggregatorEndpointUrl = "https://aggregator.pre-release-preview.api.mithril.network/aggregator";
          mithrilAncillaryVerificationKey = "5b3138392c3139322c3231362c3135302c3131342c3231362c3233372c3231302c34352c31382c32312c3139362c3230382c3234362c3134362c322c3235322c3234332c3235312c3139372c32382c3135372c3230342c3134352c33302c31342c3232382c3136382c3132392c38332c3133362c33365d";
          mithrilEraReaderParams = {
            address = "addr_test1qrv5xfwh043mlc3vk5d97s4nmhxu7cmleyssvhx37gkfyejfe8d38v3vsfgetjafgrsdc49krug8wf04h5rmtengtejqlxrksk";
            verification_key = "5b35352c3232382c3134342c38372c3133382c3133362c34382c382c31342c3138372c38352c3134382c39372c3233322c3235352c3232392c33382c3234342c3234372c3230342c3139382c31332c33312c3232322c32352c3136342c35322c3130322c39312c3132302c3230382c3134375d";
          };
          mithrilGenesisVerificationKey = "5b3132372c37332c3132342c3136312c362c3133372c3133312c3231332c3230372c3131372c3139382c38352c3137362c3139392c3136322c3234312c36382c3132332c3131392c3134352c31332c3233322c3234332c34392c3232392c322c3234392c3230352c3230352c33392c3233352c34345d";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
          ];
          edgePort = 3001;
          networkConfig = import ./preview-config.nix // minNodeVersion;
          useLedgerAfterSlot = 130550434;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };

        dijkstra = rec {
          useByronWallet = false;
          private = false;
          domain = "play.dev.cardano.org";
          relaysNew = "dijkstra-node.play.dev.cardano.org";
          explorerUrl = "https://dijkstra-explorer.play.dev.cardano.org";
          smashUrl = "https://dijkstra-smash.play.dev.cardano.org";
          metadataUrl = "https://metadata.play.dev.cardano.org";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
          ];
          edgePort = 3001;
          # The running network needs the 11.2 ledger and legacy config.
          # Remove both overrides when the network respins.
          networkConfig = import ./dijkstra-config.nix // {
            MinNodeVersion = "11.2.0";
          };
          configFormat = "legacy";
          useLedgerAfterSlot = 4924832;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };

        leios = rec {
          useByronWallet = false;
          private = false;
          domain = "play.dev.cardano.org";
          relaysNew = "leios-node.play.dev.cardano.org";
          explorerUrl = "https://leios-explorer.play.dev.cardano.org";
          smashUrl = "https://leios-smash.play.dev.cardano.org";
          metadataUrl = "https://metadata.play.dev.cardano.org";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
          ];
          edgePort = 3001;
          networkConfig = import ./leios-config.nix // {
            MinNodeVersion = "11.3.0.164-rc-2026w51";
          };

          # The W51 standalone launcher edits top-level TraceOptions.
          # Its egress and adaptive endorsement settings also need the
          # prototype's extended schema when using an envelope.
          configFormat = "legacy";

          useLedgerAfterSlot = 1000;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };

        sanchonet = rec {
          useByronWallet = false;
          private = false;
          domain = "play.dev.cardano.org";
          relaysNew = "sanchonet-node.play.dev.cardano.org";
          explorerUrl = "https://sanchonet-explorer.play.dev.cardano.org";
          smashUrl = "https://sanchonet-smash.play.dev.cardano.org";
          metadataUrl = "https://metadata.play.dev.cardano.org";
          edgeNodes = [
            {
              addr = relaysNew;
              port = 3001;
            }
          ];
          edgePort = 3001;
          networkConfig = import ./sanchonet-config.nix // minNodeVersion;
          useLedgerAfterSlot = 110419201;
          extraDbSyncConfig = {
            enableFutureGenesis = true;
          };
        };
      };

  # Move dead envs here for a grace period with an added deprecation warn trace prior to deletion.
  dead_environments = {
  };

  # TODO: add flag to disable with forEnvironments instead of hard-coded list?
  forEnvironments = f: mapAttrs (name: env: f (env // { inherit name; })) environments;
  forEnvironmentsCustom =
    f: environments: mapAttrs (name: env: f (env // { inherit name; })) environments;
  eachEnv = flip pipe [
    (forEach (attrNames environments))
    listToAttrs
  ];

  cardanoConfig = ./.;

  protNames = {
    RealPBFT = {
      n = "byron";
    };
    TPraos = {
      n = "shelley";
    };
    Cardano = {
      n = "byron";
      shelley = "shelley";
      alonzo = "alonzo";
      conway = "conway";
      dijkstra = "dijkstra";
    };
  };

  configHtml = environments: ''
    <!DOCTYPE html>
    <html>
      <head>
        <title>Cardano Configurations</title>
        <meta charset="UTF-8">
        <meta name="viewport" content="width=device-width, initial-scale=1">
        <link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/bulma@0.8.0/css/bulma.min.css">
        <script defer src="https://use.fontawesome.com/releases/v5.3.1/js/all.js"></script>
      </head>
      <body>
        <section class="hero is-small is-primary">
          <div class="hero-body">
            <div class="container">
              <h1 class="title is-1">
                Cardano
              </h1>
              <h2 class="subtitle is-3">
                Configurations
              </h2>
            </div>
          </div>
        </section>

        <section class="section">
          <div class="container">
            <div class="table-container">
              <table class="table is-narrow is-fullwidth">
                <thead>
                  <tr>
                    <th>Cluster</th>
                    <th>Config</th>
                  </tr>
                </thead>
                <tbody>
                  ${toString (
                    mapAttrsToList (
                      env: value:
                      let
                        p = value.consensusProtocol;
                      in
                      ''
                        <tr>
                          <td>${env}</td>
                          <td>
                            <div class="buttons has-addons">
                              <a class="button is-primary" href="${env}-config.json">config</a>
                              <a class="button is-info" href="${env}-${protNames.${p}.n}-genesis.json">${protNames.${p}.n}Genesis</a>
                              ${optionalString (p == "Cardano")
                                ''
                                  <a class="button is-info" href="${env}-${protNames.${p}.shelley}-genesis.json">${protNames.${p}.shelley}Genesis</a>
                                      <a class="button is-info" href="${env}-${protNames.${p}.alonzo}-genesis.json">${protNames.${p}.alonzo}Genesis</a>''
                              }
                              ${optionalString (p == "Cardano" && value.nodeConfig ? ConwayGenesisFile)
                                ''<a class="button is-info" href="${env}-${protNames.${p}.conway}-genesis.json">${protNames.${p}.conway}Genesis</a>''
                              }
                              ${optionalString (p == "Cardano" && value.nodeConfig ? DijkstraGenesisFile)
                                ''<a class="button is-info" href="${env}-${protNames.${p}.dijkstra}-genesis.json">${protNames.${p}.dijkstra}Genesis</a>''
                              }
                              <a class="button is-info" href="${env}-topology.json">topology</a>
                              <a class="button is-info" href="${env}-peer-snapshot.json">peer-snapshot</a>
                              ${optionalString (
                                value.nodeConfig ? CheckpointsFile
                              ) ''<a class="button is-info" href="${env}-checkpoints.json">checkpoints</a>''}
                              <a class="button is-primary" href="${env}-db-sync-config.json">db-sync config</a>
                              <a class="button is-primary" href="${env}-submit-api-config.json">submit-api config</a>
                              <a class="button is-primary" href="${env}-mithril-signer-config.json">mithril-signer config</a>
                              <a class="button is-primary" href="rest-config.json">rest config</a>
                              <a class="button is-primary" href="${env}-tracer-config.json">tracer config</a>
                            </div>
                          </td>
                        </tr>
                      ''
                    ) environments
                  )}
                </tbody>
              </table>
            </div>
          </div>
        </section>
      </body>
    </html>
  '';

  # Node config keys kept on purpose even though cardano-config does not resolve
  # them.  Everything else unrecognised fails mkConfigLint.
  #
  # All four are dropped by cardano-config migrate, so none reaches the
  # enveloped config.  They stay in the legacy config, but not for the same
  # reason and not for the same span:
  #
  #   * POM requires `LastKnownBlockVersion-Major` and `-Minor` with `.:`, so a
  #     legacy config missing either fails to parse.  It defaults `-Alt`, which
  #     is kept alongside them.
  #
  #   * Protocol has no reader.  POM takes it `.:?` defaulting to Cardano.  It
  #     is kept only so this series changes the shape of the published configs
  #     without changing their content.
  #
  # So Protocol can go as soon as changing content is acceptable, and the
  # block-version keys go with POM.
  allowedConfigKeys = [
    "LastKnownBlockVersion-Major"
    "LastKnownBlockVersion-Minor"
    "LastKnownBlockVersion-Alt"
    "Protocol"
  ];

  # Per environment additions to the above.
  allowedConfigKeysFor = {
    # The Leios prototype reads two keys missing from the pinned schema
    # and the flat TxSubmissionLogicVersion that v4 migrates to TxSubmissionLogic.
    leios = [
      "EgressBudgetMbps"
      "LeiosAdaptiveEndorsements"
      "TxSubmissionLogicVersion"
    ];
  };

  # Flat node configs to lint.  The testnet template is included because
  # cardano-parts copies it when standing up a new network.
  #
  # `preview-lsm` stands in for a host rather than an environment: the nixos
  # service assembles the config it envelopes, so a key it adds is linted
  # nowhere else.  It mirrors the `withUtxoHdLsmt` branch of `baseInstanceConfig`
  # in cardano-node-service.nix, the only place the service adds config keys of
  # its own that the environments do not carry.  Being a hand-kept mirror it
  # drifts silently if that branch grows; it catches a top-level key, not the
  # nested shape, which is what `scoped` in envelope.nix is for.
  lintTargets = mapAttrs (name: env: env.nodeConfig) environments // {
    testnet-template = fromJSON (readFile ./testnet-template/config.json);
    preview-lsm = recursiveUpdate environments.preview.nodeConfig {
      LedgerDB = {
        Backend = "V2LSM";
        LSMDatabasePath = "/ephemeral/cardano-node/";
      };
    };
  };

  # What the parity check feeds through both implementations: everything the
  # lint covers, plus the shapes a consumer can hand `mkEnvelope` that no
  # environment produces.  The nixos service assembles the config it envelopes,
  # so those are the ones that reach `mkEnvelope` without being published here.
  #
  # Omit `$schema` from these fixtures. For the current format, `migrate`
  # preserves a custom URL while `mkEnvelope` always stamps the upstream URL.
  parityTargets = lintTargets // {
    envelope-shaped = {
      Configuration.Network.MaxConcurrencyDeadline = 7;
    };
    envelope-and-flat = {
      ConsensusMode = "PraosMode";
      Configuration.Network.MaxConcurrencyDeadline = 7;
    };
    section-over-flat = {
      ConsensusMode = "PraosMode";
      Consensus.ConsensusMode = "GenesisMode";
    };
    section-over-flat-in-envelope.Configuration = {
      ConsensusMode = "PraosMode";
      Consensus.ConsensusMode = "GenesisMode";
    };
    flat-in-envelope.Configuration.PreparedForging = false;
    section-over-flat-object = {
      TraceOptions."".severity = "Debug";
      HermodTracing.TraceOptions."".detail = "DNormal";
    };
    tracing-file.Configuration.HermodTracing = "tracing.json";
    dijkstra-from-testing = {
      Version = 4;
      Configuration.Testing = {
        DijkstraGenesisFile = "dijkstra-genesis.json";
        DijkstraGenesisHash = "old-hash";
      };
    };
    dijkstra-keep-testing.Configuration = {
      Protocol.RequiresNetworkMagic = "RequiresMagic";
      Testing = {
        DijkstraGenesisFile = "dijkstra-genesis.json";
        ExperimentalHardForksEnabled = false;
      };
    };
    # A partial override must never borrow the other section's hash.
    dijkstra-protocol-wins.Configuration = {
      Protocol.DijkstraGenesisFile = "new.json";
      Testing = {
        DijkstraGenesisFile = "old.json";
        DijkstraGenesisHash = "old-hash";
      };
    };
    v3-options = {
      PreparedForging = false;
      PerasEnabled = true;
      AnnouncementAgeLimits = {
        Send = 30;
        Receive = 60;
      };
    };
    legacy-leios-announcement-age-limits = {
      LeiosAnnouncementAgeLimits = {
        Send = 300;
        Receive = 600;
      };
    };
    tx-submission-default.TxSubmissionMaxTxIdsToRequest = 12;
    tx-submission-v1 = {
      TxSubmissionLogicVersion = "TxSubmissionLogicV1";
      TxSubmissionMaxUnacknowledgedTxIds = 24;
    };
    tx-submission-v2 = {
      TxSubmissionLogicVersion = "TxSubmissionLogicV2";
      TxSubmissionMaxUnacknowledgedTxIds = 24;
      TxSubmissionMaxTxIdsToRequest = 12;
    };
    tx-submission-mixed = {
      TxSubmissionMaxUnacknowledgedTxIds = 24;
      TxSubmissionMaxTxIdsToRequest = 12;
      Configuration.Network.TxSubmissionLogic.V2.MaxTxIdsToRequest = 8;
    };
    tx-submission-invalid = {
      TxSubmissionLogicVersion = "Invalid";
      TxSubmissionMaxTxIdsToRequest = 12;
    };
    old-section-names = {
      Configuration.StorageConfig.LedgerDB.QueryBatchSize = 100000;
    };
    flat-lsm-backend = {
      LedgerDB = {
        Backend = "V2LSM";
        LSMDatabasePath = "/ephemeral/cardano-node/";
      };
    };
    flat-snapshot-options = {
      LedgerDB = {
        Backend = "V2InMemory";
        SnapshotInterval = 86400;
        NumOfDiskSnapshots = 2;
      };
    };
    mithril-snapshots = {
      LedgerDB = {
        Snapshots = "Mithril";
      };
    };
    renamed-keys = {
      TargetNumberOfRootPeers = 60;
      AcceptedConnectionsLimit = {
        hardLimit = 1024;
        softLimit = 768;
        delay = 5;
      };
    };
    removed-keys = {
      Protocol = "Cardano";
      LastKnownBlockVersion-Major = 3;
      MaxKnownMajorProtocolVersion = 2;
    };
  };

  # Both implementations must reject these before regrouping can overwrite
  # a file path or a section rename can hide an invalid legacy value.
  rejectedTargets = {
    network-file-with-flat-key = {
      Configuration.Network = "network.json";
      TxSubmissionLogicVersion = "TxSubmissionLogicV2";
    };
    shadowed-network-file = {
      NetworkConfig = "network.json";
      Configuration.Network.MaxConcurrencyDeadline = 7;
    };
    non-object-storage.Configuration.Storage = false;
  };

  # Run each target through `mkEnvelope` and through the pinned
  # `cardano-config migrate`, and fail on any difference.
  #
  # This is the check `mkConfigDrift` cannot be: drift compares the key tables
  # copied out of Migrate.hs, so it is blind to a transformation that was never
  # mirrored at all.  Both the flat `LedgerDB` fold and the dropped
  # `Configuration` body were that shape, and both pass a table comparison.
  #
  # `exe` is a cardano-config binary, taken as an argument rather than through
  # `callPackage` on purpose. Only the CI caller needs the experimental
  # fetch-closure feature to retrieve the signed Hydra build.
  mkConfigParity =
    exe: targets:
    let
      flatOf = name: writeText "${name}-flat.json" (toJSON targets.${name});
      wantOf = name: writeText "${name}-envelope.json" (toJSON (envelope.mkEnvelope targets.${name}));

      checks = lib.concatMapStringsSep "\n" (name: "check ${name} ${flatOf name} ${wantOf name}") (
        attrNames targets
      );

      rejectionChecks = lib.concatMapStringsSep "\n" (name:
        let
          input = rejectedTargets.${name};
          result = builtins.tryEval (toJSON (envelope.mkEnvelope input));
          file = writeText "${name}.json" (toJSON input);
        in
        if result.success then throw "FAIL ${name}: mkEnvelope accepted an invalid section"
        else ''
          if cardano-config migrate "${file}" > /dev/null 2>&1; then
            echo "FAIL ${name}: cardano-config migrate accepted an invalid section"
            status=1
          else
            echo "ok ${name} (rejected)"
          fi
        ''
      ) (attrNames rejectedTargets);

      passed = writeText "cardano-config-parity.json" (toJSON {
        checked = attrNames targets;
        rejected = attrNames rejectedTargets;
        against = "cardano-config migrate, from the pinned revision";
      });
    in
    runCommand "cardano-config-parity"
      {
        nativeBuildInputs = [
          exe
          jq
          diffutils
        ];
      }
      ''
        status=0

        check() {
          name="$1"
          flat="$2"
          want="$3"

          if ! cardano-config migrate "$flat" > "$name.got" 2> "$name.err"; then
            echo "FAIL $name: cardano-config migrate exited non-zero"
            sed 's/^/  /' "$name.err"
            status=1
            return
          fi

          jq -S . "$name.got" > "$name.got.norm"
          jq -S . "$want" > "$name.want.norm"

          if diff -u "$name.want.norm" "$name.got.norm" > "$name.diff"; then
            echo "ok $name"
          else
            echo "FAIL $name: mkEnvelope and cardano-config migrate disagree"
            echo "  -- is mkEnvelope, ++ is migrate"
            sed 's/^/  /' "$name.diff"
            status=1
          fi
        }

        ${checks}
        ${rejectionChecks}

        if [ "$status" -ne 0 ]; then
          echo
          echo "envelope.nix no longer reproduces cardano-config migrate.  Mirror the"
          echo "transformation it is missing, or record the divergence in the module header."
          exit 1
        fi

        cp ${passed} $out
      '';

  # Report every top-level config key cardano-config would not resolve.  Fails
  # the build if there are any, listing them per environment.
  #
  # This is the check the JSON schemas cannot do: neither schema sets
  # additionalProperties, so a stray or removed key validates clean against
  # them.  The recognised key set is read from the schemas, so bumping the
  # cardano-config pin keeps it current.
  #
  # Deliberately a derivation rather than an eval time assert.  cardano-lib is
  # imported by every downstream consumer, and a failing assert here would break
  # their evaluation rather than just this check.
  mkConfigLint =
    targets:
    let
      findings = mapAttrsToList (name: nodeConfig: {
        inherit name;
        keys = envelope.unrecognisedKeys (
          allowedConfigKeys ++ (allowedConfigKeysFor.${name} or [ ])
        ) nodeConfig;
      }) targets;

      bad = filter (f: f.keys != [ ]) findings;

      # On success the output is the evidence, not an empty file: what was checked
      # and what was allowed through, so a green job stays auditable after the
      # build log is gone and two revisions can be diffed against each other.
      passed = writeText "cardano-config-lint.json" (toJSON {
        checked = attrNames targets;
        recognisedKeys = envelope.recognisedKeys;
        allowed = {
          all = allowedConfigKeys;
          perEnvironment = allowedConfigKeysFor;
        };
      });
    in
    runCommand "cardano-config-lint" { } (
      if bad == [ ] then
        ''
          echo "no unrecognised node config keys in: ${toString (attrNames targets)}"
          cp ${passed} $out
        ''
      else
        ''
          echo "node config keys cardano-config will not resolve:"
          ${toString (
            map (f: ''
              echo "  ${f.name}: ${toString f.keys}"
            '') bad
          )}
          echo
          echo "Each is either a key cardano-config removed, or a typo it would keep"
          echo "and warn about on every parse.  Drop it, or add it to"
          echo "allowedConfigKeys in cardano-lib/default.nix if it is deliberate."
          exit 1
        ''
    );

  # Fails if `envelope.nix` and the pinned cardano-config disagree about any
  # value it cannot derive from the JSON schemas.
  #
  # `propertyToSection`, `sections` and `envelopeKeys` are read from the schemas,
  # so a pin bump carries them automatically and they need no check.  The rename
  # and drop tables, and the format version, exist only as Haskell literals, so
  # they are restated in `envelope.nix` and compared here.  `removedFields` alone
  # gained two entries between cardano-config 1.0.0.0 and 1.1.0.0, so this is the
  # drift that actually happens.
  #
  # Deliberately a derivation rather than an eval time assert, for the same
  # reason as `mkConfigLint`: cardano-lib is imported by every downstream
  # consumer and a failing assert would break their evaluation.
  #
  # What this cannot catch is behaviour.  It compares the tables copied out of
  # Migrate.hs, so a transformation that was never mirrored at all passes it.
  # `mkConfigParity` is the check for that, run from the parity workflow under
  # .github rather than from here, since it needs a cardano-config binary.
  #
  # Temporary by design.  This check polices tables that only exist because the
  # envelope is derived from a legacy source of truth; writing each
  # `<env>-config.nix` in envelope shape deletes the tables and this job with
  # them.  See the header of envelope.nix for what has to land first.
  mkConfigDrift =
    let
      drifted = filterAttrs (name: ours: ours != envelope.upstream.${name}) envelope.driftPairs;
      names = attrNames drifted;

      # On success the output is the agreed-upon values rather than an empty file,
      # so a green job records what the pin said at this revision and two
      # revisions can be diffed to see which tables moved.
      passed = writeText "cardano-config-drift.json" (toJSON {
        agreed = envelope.driftPairs;
        derivedFromSchemas = {
          inherit (envelope) sections;
          propertyToSection = envelope.propertyToSection;
        };
      });
    in
    runCommand "cardano-config-drift" { } (
      if names == [ ] then
        ''
          echo "envelope.nix agrees with the cardano-config pin on: ${toString (attrNames envelope.driftPairs)}"
          cp ${passed} $out
        ''
      else
        ''
          echo "envelope.nix disagrees with the pinned cardano-config source:"
          ${toString (
            map (n: ''
              echo "  ${n}"
              echo "    envelope.nix: ${toJSON envelope.driftPairs.${n}}"
              echo "    cardano-config: ${toJSON envelope.upstream.${n}}"
            '') names
          )}
          echo
          echo "Update the corresponding binding in cardano-lib/envelope.nix to match,"
          echo "then re-check that mkEnvelope still reproduces cardano-config migrate."
          echo
          echo "A null on the cardano-config side means the extraction found nothing,"
          echo "which usually means upstream reformatted the literal rather than"
          echo "changed it; the parsing in envelope.nix is line based."
          exit 1
        ''
    );

  # Validate every published node config against the JSON schema from the
  # cardano-config pin.
  #
  # This validates the artifact, not the attrset.  `mkConfigLint` reads
  # `env.nodeConfig`; this reads what `mkConfigHtml` writes, after the genesis
  # paths are rewritten to the sibling files, because that is the file an
  # operator downloads.
  #
  # Only the enveloped dialect is covered.  The pin ships a single schema,
  # `config.schema.json`, describing the envelope; the legacy one-file schema
  # that cardano-config 1.x carried is gone, so a legacy environment has nothing
  # to validate against.  Those are named in the output rather than passed over
  # in silence.
  #
  # `testnet-template/config.json` is deliberately not a target even though
  # `mkConfigLint` covers it.  It names five genesis files and supplies no
  # hashes, which downstream tooling fills in per network, so it cannot satisfy
  # a schema that makes them mandatory.  It is also never published, so there
  # is no artifact to check.
  #
  # What this cannot catch is a stray key.  The schema sets
  # `additionalProperties` nowhere, at any depth, so an unrecognised key
  # validates clean.  `mkConfigLint` covers that at the top level of the legacy
  # config and nothing covers one nested inside a section.
  #
  # Deliberately a derivation rather than an eval time assert, for the same
  # reason as `mkConfigLint` and `mkConfigDrift`.
  mkConfigSchema =
    environments:
    let
      schema = "${cardanoConfigSrc}/schemas/config.schema.json";

      byFormat = partition (env: environments.${env}.configFormat == "enveloped") (
        attrNames environments
      );

      published = mkConfigHtml environments;
      targets = map (env: "${published}/${env}-config.json") byFormat.right;

      # The `$id` upstream gives the schema is the same URL `envelope.nix` stamps
      # into every config we publish.  Were a pin bump to move one and not the
      # other, our documents would claim conformance to a schema this job never
      # read, which is the one failure the validation itself cannot show.
      schemaId = (fromJSON (readFile schema))."$id";

      # On success the output is the evidence rather than an empty file, matching
      # the other two jobs: what was validated, what was not, and against which
      # schema, so a green job stays readable after the build log is gone.
      passed = writeText "cardano-config-schema.json" (toJSON {
        inherit schemaId;
        schema = "cardano-config pin, schemas/config.schema.json";
        validated = byFormat.right;
        skippedLegacyDialect = byFormat.wrong;
        notCovered = {
          testnet-template = "names genesis files without hashes, which the schema requires";
        };
      });
    in
    runCommand "cardano-config-schema" { buildInputs = [ yajsv ]; } (
      if schemaId != envelope.schemaUrl then
        ''
          echo "the pinned schema and the \$schema we publish disagree:"
          echo "  cardano-config \$id: ${schemaId}"
          echo "  envelope.nix:        ${envelope.schemaUrl}"
          echo
          echo "Every enveloped config we publish would claim conformance to a schema"
          echo "this job did not validate it against.  Reconcile schemaUrl in"
          echo "cardano-lib/envelope.nix with the pin before trusting either."
          exit 1
        ''
      else
        ''
          yajsv -s ${schema} ${toString targets}
          cp ${passed} $out
        ''
    );

  # Any environments using the HFC protocol of "Cardano" need a second genesis file attribute of
  # genesisFileHfc in order to generate the html table in mkConfigHtml
  mkConfigHtml =
    environments:
    runCommand "cardano-html" { buildInputs = [ jq ]; } ''
      mkdir -p $out/nix-support
      cp ${writeText "config.html" (configHtml environments)} $out/index.html
      ${toString (
        mapAttrsToList (
          env: value:
          let
            p = value.consensusProtocol;
            genesisFile = {
              GenesisFile = "${env}-${protNames.${p}.n}-genesis.json";
            };
            genesisFiles = {
              ByronGenesisFile = "${env}-${protNames.${p}.n}-genesis.json";
              ShelleyGenesisFile = "${env}-${protNames.${p}.shelley}-genesis.json";
              AlonzoGenesisFile = "${env}-${protNames.${p}.alonzo}-genesis.json";
            }
            // (optionalAttrs (p == "Cardano" && value.nodeConfig ? ConwayGenesisFile) {
              ConwayGenesisFile = "${env}-${protNames.${p}.conway}-genesis.json";
            })
            // (optionalAttrs (p == "Cardano" && value.nodeConfig ? DijkstraGenesisFile) {
              DijkstraGenesisFile = "${env}-${protNames.${p}.dijkstra}-genesis.json";
            })
            // (optionalAttrs (value.nodeConfig ? CheckpointsFile) {
              CheckpointsFile = "${env}-checkpoints.json";
            });

            # The config as published, ie with genesis paths rewritten to the
            # sibling files copied below rather than absolute store paths.
            relativeNodeConfig = value.nodeConfig // (if p != "Cardano" then genesisFile else genesisFiles);

            # One config per environment, in whichever dialect that environment
            # selects.  See `configFormat` above.
            publishedNodeConfig =
              if value.configFormat == "enveloped" then
                envelope.mkEnvelope relativeNodeConfig
              else if value.configFormat == "legacy" then
                relativeNodeConfig
              else
                throw (
                  "cardanoLib: ${env} sets configFormat = \"${value.configFormat}\";"
                  + " expected \"enveloped\" or \"legacy\""
                );
          in
          ''
            ${jq}/bin/jq . < ${toFile "${env}-config.json" (toJSON publishedNodeConfig)} > $out/${env}-config.json
            ${optionalString (p == "RealPBFT" || p == "Byron") ''
              cp ${value.nodeConfig.GenesisFile} $out/${env}-${protNames.${p}.n}-genesis.json
            ''}
            ${optionalString (p == "TPraos") ''
              cp ${value.nodeConfig.GenesisFile} $out/${env}-${protNames.${p}.n}-genesis.json
            ''}
            ${optionalString (p == "Cardano") ''
              cp ${value.nodeConfig.ShelleyGenesisFile} $out/${env}-${protNames.${p}.shelley}-genesis.json
              cp ${value.nodeConfig.ByronGenesisFile} $out/${env}-${protNames.${p}.n}-genesis.json
              cp ${value.nodeConfig.AlonzoGenesisFile} $out/${env}-${protNames.${p}.alonzo}-genesis.json
            ''}
            ${optionalString (p == "Cardano" && value.nodeConfig ? ConwayGenesisFile) ''
              cp ${value.nodeConfig.ConwayGenesisFile} $out/${env}-${protNames.${p}.conway}-genesis.json
            ''}
            ${optionalString (p == "Cardano" && value.nodeConfig ? DijkstraGenesisFile) ''
              cp ${value.nodeConfig.DijkstraGenesisFile} $out/${env}-${protNames.${p}.dijkstra}-genesis.json
            ''}
            ${jq}/bin/jq . < ${
              toFile "${env}-db-sync-config.json" (
                toJSON (value.dbSyncConfig // { NodeConfigFile = "${env}-config.json"; })
              )
            } > $out/${env}-db-sync-config.json
            ${jq}/bin/jq . < ${toFile "${env}-submit-api-config.json" (toJSON value.submitApiConfig)} > $out/${env}-submit-api-config.json
            ${jq}/bin/jq . < ${toFile "${env}-mithril-signer-config.json" (toJSON value.mithrilSignerConfig)} > $out/${env}-mithril-signer-config.json
            ${jq}/bin/jq . < ${toFile "${env}-tracer-config.json" (toJSON value.tracerConfig)} > $out/${env}-tracer-config.json
            ${jq}/bin/jq . < ${mkTopology value} > $out/${env}-topology.json
            ${jq}/bin/jq . < ${./${env}/peer-snapshot.json} > $out/${env}-peer-snapshot.json
            ${optionalString (value.nodeConfig ? CheckpointsFile) ''
              ${jq}/bin/jq . < ${./${env}/checkpoints.json} > $out/${env}-checkpoints.json
            ''}
          ''
        ) environments
      )}
      ${jq}/bin/jq . < ${toFile "rest-config.json" (toJSON defaultExplorerLogConfig)} > $out/rest-config.json
      echo "report cardano $out index.html" > $out/nix-support/hydra-build-products
    '';

in
{
  inherit
    cardanoConfig
    defaultExplorerLogConfig
    defaultLogConfig
    defaultSubmitApiConfig
    defaultTracerConfig
    eachEnv
    forEnvironments
    forEnvironmentsCustom
    lintTargets
    mkConfigHtml
    mkConfigLint
    mkConfigParity
    mkConfigSchema
    parityTargets
    mkEdgeTopologyP2P
    mkExplorerConfig
    mkMithrilSignerConfig
    mkProxyTopology
    mkTopology
    ;

  # Flat config to the cardano-config envelope, and the key to component
  # mapping it is built from.
  inherit (envelope) mkEnvelope propertyToSection;

  # For callers that assemble a legacy config of their own and want to check it
  # before enveloping.  `unrecognisedKeys` reports what cardano-config would
  # not resolve, naming keys as written, so a `renamedKeys` name is reported
  # rather than quietly migrated.  It returns three kinds of key and they need
  # telling apart: a `renamedKeys` name still applies under its new name, a
  # `removedKeys` name is dropped on purpose, and anything else is kept outside
  # every section where the node ignores it.  Only the last is a fault.
  inherit (envelope)
    recognisedKeys
    removedKeys
    renamedKeys
    unrecognisedKeys
    ;

  # Drift detection against the cardano-config pin, see mkConfigDrift.
  inherit mkConfigDrift;

  # For now we export live and dead environments.
  environments = environments // dead_environments;
}

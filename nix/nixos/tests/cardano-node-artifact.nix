{
  pkgs,
  cardano-node-linux,
  ...
}: let
  inherit (builtins) attrNames fromJSON readFile toString;
  inherit (cardanoLib) environments;
  inherit (cardanoNodePackages) cardano-cli;
  inherit (lib) getAttrs getExe foldl' makeBinPath recursiveUpdate;
  inherit (pkgs) cardanoLib cardanoNodePackages gnutar gzip jq lib;

  # NixosTest script fns supporting a timeout have a default of 900 seconds.
  timeout = toString 30;

  environments' = getAttrs ["mainnet" "preprod" "preview"] environments;
  envs = attrNames environments';
  getMagic = env: toString (fromJSON (readFile environments.${env}.nodeConfig.ShelleyGenesisFile)).networkMagic;

  mkSvcTest = env: {
    "cardano-node-${env}" = {
      serviceConfig = {
        WorkingDirectory = "/var/lib/cardano-node-${env}";
        StateDirectory = "cardano-node-${env}";
      };

      preStart = ''
        mkdir -p /run/cardano-node
        cp -v /opt/cardano-node-linux/share/${env}/* ./
      '';

      script = ''
        /opt/cardano-node-linux/bin/cardano-node run \
          --config config.json \
          --topology topology.json \
          --database-path db \
          --socket-path node.socket \
          --tracer-socket-path-connect /tmp/tracer.socket \
          --port 3001
      '';
    };

    "cardano-tracer-${env}" = {
      serviceConfig = {
        WorkingDirectory = "/var/lib/cardano-tracer-${env}";
        StateDirectory = "cardano-tracer-${env}";
      };

      preStart = ''
        cp -v /opt/cardano-node-linux/share/${env}/* ./
      '';

      script = ''
        /opt/cardano-node-linux/bin/cardano-tracer \
          --config tracer-config.json \
          --state-dir /var/lib/cardano-tracer
      '';
    };
  };

  # Only newer nixpkgs have have timeout args for all wait_for_.* fns.
  # Use the generic wait_until_succeeds w/ timeout arg until nixpkgs is bumped.
  mkScriptTest = env: ''
    # Cardano-tracer startup
    machine.systemctl("start cardano-tracer-${env}.service")
    machine.wait_for_unit("cardano-tracer-${env}.service", timeout=${timeout})
    machine.wait_until_succeeds("[ -S /tmp/tracer.socket ]", timeout=${timeout})
    machine.wait_until_succeeds("nc -z localhost 12808", timeout=${timeout})
    print(machine.succeed("cat /var/lib/cardano-tracer-${env}/tracer-config.json"))

    # Cardano-node startup
    machine.systemctl("start cardano-node-${env}.service")
    machine.wait_for_unit("cardano-node-${env}.service", timeout=${timeout})
    machine.wait_until_succeeds("[ -S /var/lib/cardano-node-${env}/node.socket ]", timeout=${timeout})
    machine.wait_until_succeeds("nc -z localhost 12798", timeout=${timeout})
    machine.wait_until_succeeds("nc -z localhost 3001", timeout=${timeout})
    print(machine.succeed("cat /var/lib/cardano-node-${env}/config.json"))

    # Cardano-node tests
    machine.succeed("systemctl status cardano-node-${env}.service")

    # Startup can succeed even when the node migrates the bundled config or ignores keys.
    report = machine.succeed(
      "journalctl -u cardano-node-${env}.service --no-pager -o cat --grep='cardano-config:'"
    )
    if "own parser was not run" not in report:
        raise Exception("${env}: expected an enveloped config\n" + report)
    if any(warning in report for warning in (
        "not in the current canonical format",
        "It was migrated in memory",
        "unrecognised configuration key(s)",
    )):
        raise Exception("${env}: bundled config needs updating\n" + report)

    # Pipefail keeps a cli failure from being masked by jq, and selecting
    # .sample fails the assertion on empty output or a changed json shape.
    out = machine.succeed(
      "set -o pipefail; ${getExe cardano-cli} ping -c 1 -m ${getMagic env} -q --json 127.0.0.1:3001 | ${getExe jq} -ec .sample"
    )
    print("ping ${env}:", out)

    # Cardano-tracer tests
    machine.succeed("systemctl status cardano-tracer-${env}.service")
    machine.succeed("[ -s /tmp/cardano-tracer/machine_3001/node.log ]")

    # Cardano-node stop
    machine.succeed("systemctl stop cardano-node-${env}")
    machine.wait_until_fails("nc -z localhost 12798", timeout=${timeout})
    machine.wait_until_fails("nc -z localhost 3001", timeout=${timeout})

    # Cardano-tracer stop
    machine.succeed("systemctl stop cardano-tracer-${env}")
    machine.wait_until_fails("nc -z localhost 12808", timeout=${timeout})
    print(machine.succeed("rm -rfv /tmp/cardano-tracer /tmp/tracer.socket"))
  '';
in {
  name = "cardano-node-artifact-test";
  nodes = {
    machine = {config, ...}: {
      nixpkgs.pkgs = pkgs;

      # Without a nameserver the dns resolver is built from an empty list and
      # throws BadConfiguration, which killed the node on the aarch64 builder.
      networking.nameservers = ["127.0.0.1"];

      # The default disk size of 1024 MB is insufficient for the binary artifact
      # and tar gzip expansion.
      virtualisation.diskSize = 2048;

      system.activationScripts.prepTest.text = let
        binPath = makeBinPath [gnutar gzip];
      in ''
        export PATH=${binPath}:$PATH
        mkdir -p /opt/cardano-node-linux
        cp -v ${cardano-node-linux}/cardano-node-*-linux.tar.gz /opt/cardano-node-linux.tar.gz
        tar -zxvf /opt/cardano-node-linux.tar.gz -C /opt/cardano-node-linux
      '';

      systemd.services = foldl' (acc: env: recursiveUpdate acc (mkSvcTest env)) {} envs;
    };
  };

  testScript =
    ''
      start_all()
    ''
    + lib.concatMapStringsSep "\n" mkScriptTest envs;
}

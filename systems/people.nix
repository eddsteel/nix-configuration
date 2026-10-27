{ lib }:
rec {
  pubkey = user: host: builtins.readFile (./. + "/${host}/id_ecdsa.${user}.pub");
  seckey = user: host: builtins.readFile (<nix-config> + "/keys/id_ecdsa.${user}.${host}");
  pubkeys = [(pubkey "edd" "draper")];
}

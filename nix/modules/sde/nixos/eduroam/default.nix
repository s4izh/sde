# eduroam with a UPC account (NetworkManager): EAP-TTLS/PAP against UPC's
# triangulum.upc.es (cat.eduroam.org idp 1521, profile 16371). The outer
# identity anonymous@upc.edu routes the login to UPC from any eduroam site.
#
# Credentials come from environmentFile, set from sops in sde-private
# (nix/modules/sde/nixos/eduroam.nix there), a root-only file like:
#
#   EDUROAM_IDENTITY='nom.cognom'
#   EDUROAM_PASSWORD='...'
#
# Single quotes; the password must not contain one.
{ config, lib, ... }:
let
  cfg = config.sde.eduroam;
in
{
  options.sde.eduroam = {
    enable = lib.mkEnableOption "eduroam Wi-Fi profile with a UPC account";

    environmentFile = lib.mkOption {
      type = lib.types.str;
      default = "/etc/nixos/eduroam.env";
      description = "Root-only file defining EDUROAM_IDENTITY and EDUROAM_PASSWORD.";
    };
  };

  config = lib.mkIf cfg.enable {
    networking.networkmanager.enable = true;

    networking.networkmanager.ensureProfiles = {
      environmentFiles = [ cfg.environmentFile ];
      profiles.eduroam = {
        connection = {
          id = "eduroam";
          type = "wifi";
          autoconnect = true;
        };
        wifi = {
          mode = "infrastructure";
          ssid = "eduroam";
        };
        wifi-security.key-mgmt = "wpa-eap";
        "802-1x" = {
          eap = "ttls";
          phase2-auth = "pap";
          anonymous-identity = "anonymous@upc.edu";
          identity = "$EDUROAM_IDENTITY";
          password = "$EDUROAM_PASSWORD";
          # Only send the password to UPC's real login server.
          ca-cert = "${./upc-ca.pem}";
          domain-match = "triangulum.upc.es";
        };
        ipv4.method = "auto";
        ipv6 = {
          method = "auto";
          addr-gen-mode = "stable-privacy";
        };
      };
    };
  };
}

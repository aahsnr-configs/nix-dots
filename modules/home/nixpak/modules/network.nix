# Outbound networking with pasta-isolated loopback by default.
{lib, ...}: {
  etc.sslCertificates.enable = true;
  bubblewrap.network = true;
  pasta = {
    enable = lib.mkDefault true;
    mode = lib.mkDefault "isolate";
  };
}

# Local compatibility patch for `smtp-mail-0.3.0.0`

Upstream `smtp-mail-0.3.0.0` (BSD-3-Clause) is vendored for `cabal.project.drivers` so it co-resolves with `minio-hs-1.7.0` (`connection-0.3.1` / `tls-1.6.0`) and frozen `network-3.2.16.0`.
The only source modification is `import Network.Socket hiding (getHostName)` in `Network/Mail/SMTP.hs` to resolve the `getHostName` name clash introduced by `network >= 3.2.10` alongside `Network.BSD.getHostName`.

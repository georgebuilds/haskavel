---
description: Post-quantum TLS in Haskavel. Which optional packages can offer X25519MLKEM768 key exchange on outbound connections, and what it does not cover.
---

# Post-quantum TLS

With the versions pinned in the 0.3.0.2 and 0.4.0.0 driver freezes, the S3, SMTP, Redis and OAuth packages can offer hybrid post-quantum key exchange (X25519MLKEM768) on their outbound TLS connections. It is used only when the server they connect to supports it too.

Other dependency versions may not offer it. This covers the key exchange only. Certificates still use classical signatures.

See [Production drivers](/guide/production-drivers) to build these packages with the pinned versions.

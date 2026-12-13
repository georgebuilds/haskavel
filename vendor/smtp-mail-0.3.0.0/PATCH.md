# Local compatibility and hardening patches for `smtp-mail-0.3.0.0`

Upstream `smtp-mail-0.3.0.0` (BSD-3-Clause) is vendored for `cabal.project.drivers`. Its Cabal dependencies use the maintained `crypton-connection` transport and `crypton` hash implementation with the frozen network library. SMTPS and STARTTLS use the transport library’s certificate-validating defaults and supported cipher list.

Local modifications (preserving upstream `LICENSE`):

1. `Network/Mail/SMTP.hs`:
   - `import Network.Socket hiding (getHostName)` to resolve the `getHostName` name clash introduced by `network >= 3.2.10` alongside `Network.BSD.getHostName`.
   - Wrap `Conn.connectTo` in `bracketOnError ... Conn.connectionClose` inside `connectSMTPWithHostNameAndTlsSettings` and `connectSMTPWithHostNameAndTlsSettingsSTARTTLS` so failed greetings, `EHLO`, or `STARTTLS` handshakes do not leak TCP sockets.
   - Ensure `closeSMTP` runs `Conn.connectionClose` via `finally` and export `closeSMTPConnectionOnly` so timeout cleanup closes the socket unconditionally without blocking on `QUIT` / `parseResponse` under `uninterruptibleMask`.
   - Verify `code == 334` on both `AUTH LOGIN` challenge responses before transmitting Base64 username and password lines.
   - Replace partial `read`, `tail`, and `B8.tail` calls in `parseResponse`, `connectStream`, and `connectStreamSTARTTLS` with total parsing (`readMaybe`, `B8.uncons`, `drop 1`).
2. `Network/Mail/SMTP/Auth.hs`:
   - Encode `AUTH` credentials as UTF-8 (`TE.encodeUtf8 . T.pack`) instead of partial `toEnum . fromEnum` byte truncation so non-ASCII passwords do not corrupt or throw `Enum.toEnum{Word8}` errors.

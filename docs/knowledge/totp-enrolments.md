---
type: "concept"
title: "TOTP enrolments"
tags: ["authentication", "security", "totp"]
generated:
  by: "workflow:signin-algorithms"
  at: "2027-01-01T00:00:00Z"
---

# TOTP enrolments

`TotpEnrolment` in `Haskavel.Auth.Totp` holds a secret with its algorithm, digits, and period. The stored form is `v1:<algorithm>:<digits>:<period>:<Base32 secret>`, for the encrypted column that held the secret alone before. Camavel uses the same form. The starter does not store TOTP secrets.

- `legacyTotpConfig` (SHA-1, 6 digits, 30 seconds, skew 1) is the meaning of a stored secret without settings. It is written out separately from `defaultTotpConfig`. Neither may change, because applications pass `defaultTotpConfig` when they verify a stored secret, and another value would lock out those users.
- A secret alone does not show its settings. An application that used others must keep its own reader for those rows, or rewrite them in the `v1` form. Base32 does not contain `:`, so the two text forms cannot be confused. Applications can also have encrypted the raw bytes. Those can start with any bytes, including `v1:`, so nothing may guess their format from the content. They need a format column, or a conversion while every row is known to be old and sign-in and enrolment are stopped.
- The default of a format column covers only inserted rows. Every writer that replaces a secret sets the column in the same statement, also a writer of raw bytes and the writers in releases that can be rolled back to.
- A conversion changes the secret and the format in one statement, and only if the row still has the ciphertext and the format that were read, or the same row version. Otherwise it can write an old secret over a replacement. The alternative is to stop replacements. It does not write the last accepted step.
- `totpEnrolmentFromText` accepts only the exact text that `totpEnrolmentToText` writes for `v1`. Its errors are constructors without fields, because the stored text contains the secret. It has its own error type, so that `TotpError` does not get new constructors.
- A reader from before 0.4.0.0 cannot read `v1`. Every server needs the new reader before the first `v1` row is written, and every release that is rolled back to needs it after that.
- The skew is not stored. It is a choice of the server, so the functions for enrolments take it as an argument.

## Algorithm

SHA-1 stays the default. Some authenticator apps ignore the `algorithm` parameter of the QR code, and their codes would always fail against another algorithm. HMAC-SHA-1 does not depend on collision resistance.

`confirmTotpEnrolmentAt` checks the first code with the offered algorithm and with SHA-1, and records the one that matches. A code that matches both is refused, because recording the wrong algorithm would lock the user out. With one skew step it accepts up to six different codes, compared with up to three for one algorithm, so the application must limit the attempts. Sign-in tries only the recorded algorithm. Do not add a fallback there.

## Replay

A code can be the same in two steps of one window. `verifyTotpAt` refuses it when any matching step is not later than the last accepted one, and otherwise returns the latest matching step. The first rule keeps a step that an earlier release stored effective. The second makes every step up to the newest match ineligible after the application stores it. For the same arguments, including the stored step, the decision is the same as before this rule. A sequence of sign-ins can differ, because the stored step is later: an unused code of a step in between is then refused. A later window can contain the same code again in a step that was not in the window before, and that code is valid, as RFC 6238 defines codes for each step. The tests use real repeating codes.

The application stores the step. Its update must accept a missing step or a smaller one, apply to the enrolment that was checked, and change a row before the session is issued. A confirmation must use up the pending offer and save the enrolment with its step in one transaction, so that a late second write cannot move the step back. The guide has the SQL.

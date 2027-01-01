// Signs in to the starter application through Chromium with ES384, PS256, and ML-DSA-65 ID tokens.
//
// The application runs on localhost and the test provider on 127.0.0.1, so the
// session cookie must survive a real cross-site redirect. The provider signs with
// Node's crypto module, which is independent of the Haskell verifier. ML-DSA needs
// Node 24.6 or later, which brings OpenSSL 3.5.
//
// Both the OIDC and the Google slot point at the test provider. The OIDC slot has
// the default policy, which accepts ES384 and refuses PS256 and ML-DSA-65. The Google
// slot allows PS256, RS256, and ML-DSA-65, so it refuses ES384, and an RSA key that
// does not declare an alg.
// The published key set also has one wrongly typed key, and two keys with the same ID.
//
// The OIDC slot trusts one other audience. Two users of the provider have subject IDs
// that differ only by a space at the end. An application whose OIDC provider has the
// name of the Google provider must not start.
//
// Usage: node scripts/verify-oauth-id-tokens.cjs <application> <starter-cli>
// CHROME_BIN selects the browser. NODE_PATH must resolve playwright-core.
const assert = require("node:assert/strict");
const { spawn, execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const { once } = require("node:events");
const fs = require("node:fs");
const http = require("node:http");
const net = require("node:net");
const os = require("node:os");
const path = require("node:path");
const { chromium } = require("playwright-core");

const [application, cli] = process.argv.slice(2).map((file) => path.resolve(file));
const starter = path.resolve(__dirname, "../starter");
const CLIENT_ID = "browser-client";
const TRUSTED_AUDIENCE = "https://api.haskavel.test";
const UNTRUSTED_AUDIENCE = "https://other.haskavel.test";
const emailOf = (user) => `${user.toLowerCase().replace(" ", ".")}@haskavel.test`;

const newEcKey = () => crypto.generateKeyPairSync("ec", { namedCurve: "P-384" });
const newMlDsaKey = () => crypto.generateKeyPairSync("ml-dsa-65");
const newRsaKey = () => crypto.generateKeyPairSync("rsa", { modulusLength: 2048 });
const base64Url = (value) => Buffer.from(value).toString("base64url");

const { RSA_PKCS1_PADDING, RSA_PKCS1_PSS_PADDING } = crypto.constants;
const signers = {
  ES384: (input, key) => crypto.sign("sha384", input, { key, dsaEncoding: "ieee-p1363" }),
  // RFC 7518 section 3.5: MGF1 uses the message hash, and the salt has its length.
  PS256: (input, key) => crypto.sign("sha256", input, { key, padding: RSA_PKCS1_PSS_PADDING, saltLength: 32 }),
  RS256: (input, key) => crypto.sign("sha256", input, { key, padding: RSA_PKCS1_PADDING }),
  // RFC 9964: pure ML-DSA with an empty context, which is Node's default.
  "ML-DSA-65": (input, key) => crypto.sign(null, input, key),
};

function signIdToken({ alg, kid, privateKey }, claims) {
  const input = [{ alg, kid }, claims].map((part) => base64Url(JSON.stringify(part))).join(".");
  return `${input}.${base64Url(signers[alg](Buffer.from(input), privateKey))}`;
}

/** Authorization, token, and JWKS endpoints. A code records how its token is signed. */
async function startProvider() {
  const p384 = newEcKey();
  const pss = newRsaKey();
  const undeclared = newRsaKey();
  const shared = [newEcKey(), newEcKey()];
  const es384 = { alg: "ES384", kid: "p384", privateKey: p384.privateKey };
  const mlDsa = newMlDsaKey();
  // Each link of the consent page signs the token in another way.
  const grants = {
    "Approve with ES384": { alg: "ES384", kid: "p384", privateKey: p384.privateKey, user: "ES384 User" },
    "Approve with PS256": { alg: "PS256", kid: "pss", privateKey: pss.privateKey, user: "PS256 User" },
    "Approve with a forged token": { alg: "ES384", kid: "p384", privateKey: newEcKey().privateKey, user: "Forged User" },
    "Approve with ML-DSA-65": { alg: "ML-DSA-65", kid: "mldsa", privateKey: mlDsa.privateKey, user: "ML-DSA User" },
    "Approve with a forged ML-DSA token": {
      alg: "ML-DSA-65",
      kid: "mldsa",
      privateKey: newMlDsaKey().privateKey,
      user: "Forged ML-DSA User",
    },
    "Approve with an undeclared key": {
      alg: "RS256",
      kid: "undeclared",
      privateKey: undeclared.privateKey,
      user: "Undeclared User",
    },
    "Approve with a trusted audience": {
      ...es384,
      user: "Audience User",
      claims: { aud: [CLIENT_ID, TRUSTED_AUDIENCE], azp: CLIENT_ID },
    },
    "Approve with an untrusted audience": {
      ...es384,
      user: "Untrusted User",
      claims: { aud: [CLIENT_ID, TRUSTED_AUDIENCE, UNTRUSTED_AUDIENCE], azp: CLIENT_ID },
    },
    "Approve with the second key of a shared ID": {
      alg: "ES384",
      kid: "shared",
      privateKey: shared[1].privateKey,
      user: "Shared User",
    },
    "Approve as Exact User": { ...es384, user: "Exact User", claims: { sub: "subject-7" } },
    "Approve as Spaced User": { ...es384, user: "Spaced User", claims: { sub: "subject-7 " } },
  };
  const codes = new Map();
  const counts = { jwks: 0, tokens: 0 };
  let issuer;

  async function handle(req, res) {
    const url = new URL(req.url, issuer);
    const json = (status, body) => {
      res.writeHead(status, { "content-type": "application/json" }).end(JSON.stringify(body));
    };
    if (url.pathname === "/jwks") {
      counts.jwks += 1;
      const jwk = ({ publicKey }, members) => ({ ...publicKey.export({ format: "jwk" }), use: "sig", ...members });
      return json(200, {
        keys: [
          jwk(p384, { alg: "ES384", kid: 1 }),
          jwk(p384, { alg: "ES384", kid: "p384" }),
          jwk(pss, { alg: "PS256", kid: "pss" }),
          jwk(undeclared, { kid: "undeclared" }),
          // Node exports kty AKP with alg and pub.
          jwk(mlDsa, { kid: "mldsa" }),
          ...shared.map((key) => jwk(key, { alg: "ES384", kid: "shared" })),
        ],
      });
    }
    if (url.pathname === "/authorize") {
      const query = url.searchParams;
      assert.equal(query.get("client_id"), CLIENT_ID);
      assert.equal(query.get("code_challenge_method"), "S256");
      const link = ([label, signing]) => {
        const code = crypto.randomUUID();
        codes.set(code, { signing, nonce: query.get("nonce"), challenge: query.get("code_challenge") });
        const callback = new URL(query.get("redirect_uri"));
        callback.searchParams.set("code", code);
        callback.searchParams.set("state", query.get("state"));
        return `<p><a href="${callback.href.replaceAll("&", "&amp;")}">${label}</a></p>`;
      };
      res.writeHead(200, { "content-type": "text/html" });
      return res.end(`<h1>Test provider</h1>${Object.entries(grants).map(link).join("")}`);
    }
    if (url.pathname === "/token" && req.method === "POST") {
      let body = "";
      for await (const chunk of req) body += chunk;
      const form = new URLSearchParams(body);
      const grant = codes.get(form.get("code"));
      codes.delete(form.get("code"));
      const challenge = crypto.createHash("sha256").update(form.get("code_verifier") ?? "").digest("base64url");
      if (!grant || challenge !== grant.challenge) return json(400, { error: "invalid_grant" });
      counts.tokens += 1;
      const now = Math.floor(Date.now() / 1000);
      const claims = {
        iss: issuer,
        sub: grant.signing.user,
        aud: CLIENT_ID,
        iat: now,
        exp: now + 300,
        nonce: grant.nonce,
        email: emailOf(grant.signing.user),
        email_verified: true,
        name: grant.signing.user,
        ...grant.signing.claims,
      };
      return json(200, { access_token: "unused", id_token: signIdToken(grant.signing, claims) });
    }
    return json(404, { error: "not_found" });
  }

  const server = http.createServer((req, res) => {
    handle(req, res).catch((error) => {
      console.error(error);
      res.writeHead(500).end();
    });
  });
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  issuer = `http://127.0.0.1:${server.address().port}`;
  return { issuer, counts, close: () => server.close() };
}

async function freePort() {
  const server = net.createServer().listen(0, "127.0.0.1");
  await once(server, "listening");
  const { port } = server.address();
  server.close();
  await once(server, "close");
  return port;
}

/** A process killed by a signal keeps exitCode null and sets signalCode. */
const isRunning = (child) => child.exitCode === null && child.signalCode === null;

async function waitUntilReady(origin, child) {
  for (let attempt = 0; attempt < 120; attempt += 1) {
    assert.ok(isRunning(child), `The application stopped before it was ready (${child.signalCode ?? child.exitCode})`);
    const ready = await fetch(`${origin}/healthz`).then((res) => res.ok, () => false);
    if (ready) return;
    await new Promise((resolve) => setTimeout(resolve, 250));
  }
  throw new Error("The application did not start");
}

const heading = (page, name) => page.getByRole("heading", { name, exact: true }).waitFor();
const refused = async (page, origin, slot, link) => {
  const response = page.waitForResponse((res) => new URL(res.url()).pathname === `/auth/oauth/${slot}/callback`);
  await page.getByRole("link", { name: link, exact: true }).click();
  assert.equal((await response).status(), 400);
  await page.goto(`${origin}/html/verify-email`);
  assert.equal(new URL(page.url()).pathname, "/html/login");
};
/** Starts the application with a configuration that it must refuse, and gives its output. */
async function refusedStart(env) {
  const child = spawn(application, [], { cwd: starter, env, stdio: ["ignore", "pipe", "pipe"] });
  const timer = setTimeout(() => child.kill("SIGKILL"), 30000);
  let output = "";
  for (const stream of [child.stdout, child.stderr]) {
    stream.setEncoding("utf8").on("data", (chunk) => (output += chunk));
  }
  const [code] = await once(child, "close");
  clearTimeout(timer);
  assert.equal(code, 2, `The application must stop with exit code 2, not ${code}: ${output}`);
  return output;
}

const signedIn = (page, user) => page.getByText(`Signed in as ${user} (${emailOf(user)}).`).waitFor();

async function reachProvider(page, origin, issuer, slot) {
  await page.goto(`${origin}/auth/oauth/${slot}/redirect?return_to=/html/verify-email`);
  await heading(page, "Test provider");
  assert.equal(new URL(page.url()).origin, issuer);
}

async function verify() {
  const scratch = fs.mkdtempSync(path.join(os.tmpdir(), "haskavel-oauth-id-tokens-"));
  const provider = await startProvider();
  const port = await freePort();
  const origin = `http://localhost:${port}`;
  const env = {
    PATH: process.env.PATH,
    HOME: process.env.HOME,
    LANG: "C.UTF-8",
    APP_ENV: "development",
    LOG_LEVEL: "warn",
    APP_BASE_URL: origin,
    HTTP_HOST: "127.0.0.1",
    PORT: String(port),
    DB_CONNECTION: "sqlite",
    DATABASE_URL: `sqlite:${path.join(scratch, "app.sqlite")}`,
    SESSION_SECRET: crypto.randomBytes(32).toString("hex"),
    MAIL_CAPTURE_DIR: path.join(scratch, "mail"),
    OAUTH_ENABLED: "true",
    OAUTH_OIDC_CLIENT_ID: CLIENT_ID,
    OAUTH_OIDC_CLIENT_SECRET: "browser-secret",
    OAUTH_OIDC_AUTH_URL: `${provider.issuer}/authorize`,
    OAUTH_OIDC_TOKEN_URL: `${provider.issuer}/token`,
    OAUTH_OIDC_JWKS_URL: `${provider.issuer}/jwks`,
    OAUTH_OIDC_ISSUER: provider.issuer,
    OAUTH_OIDC_TRUSTED_AUDIENCES: TRUSTED_AUDIENCE,
    OAUTH_GOOGLE_CLIENT_ID: CLIENT_ID,
    OAUTH_GOOGLE_CLIENT_SECRET: "browser-secret",
    OAUTH_GOOGLE_AUTH_URL: `${provider.issuer}/authorize`,
    OAUTH_GOOGLE_TOKEN_URL: `${provider.issuer}/token`,
    OAUTH_GOOGLE_JWKS_URL: `${provider.issuer}/jwks`,
    OAUTH_GOOGLE_ISSUER: provider.issuer,
    OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS: "PS256,RS256,ML-DSA-65",
  };
  let child;
  let browser;
  try {
    execFileSync(cli, ["migrate"], { cwd: starter, env, stdio: ["ignore", "ignore", "inherit"] });
    assert.match(
      await refusedStart({ ...env, OAUTH_OIDC_PROVIDER_NAME: "google" }),
      /OAUTH_OIDC_PROVIDER_NAME .*More than one configured OAuth provider has the name "google"/,
    );
    child = spawn(application, [], { cwd: starter, env, stdio: ["ignore", "pipe", "pipe"] });
    let log = "";
    for (const stream of [child.stdout, child.stderr]) {
      stream.setEncoding("utf8").on("data", (chunk) => {
        log += chunk;
        process.stderr.write(chunk);
      });
    }
    await waitUntilReady(origin, child);
    browser = await chromium.launch({ executablePath: process.env.CHROME_BIN, headless: true });

    // Each slot refuses a token for its own reason. Except for the forged ones, every
    // token has a correct signature.
    const attacker = await browser.newContext();
    const refusals = await attacker.newPage();
    for (const [slot, link, reason] of [
      ["oidc", "Approve with a forged token", /id_token signature is invalid/],
      ["oidc", "Approve with PS256", /id_token algorithm is not allowed for this provider: PS256/],
      ["oidc", "Approve with ML-DSA-65", /id_token algorithm is not allowed for this provider: ML-DSA-65/],
      ["oidc", "Approve with an untrusted audience", /id_token names an untrusted audience.*OAUTH_OIDC_TRUSTED_AUDIENCES/],
      ["google", "Approve with a forged ML-DSA token", /id_token signature is invalid/],
      ["google", "Approve with ES384", /id_token algorithm is not allowed for this provider: ES384/],
      ["google", "Approve with an undeclared key", /key undeclared is not usable: the RSA key does not have an alg/],
    ]) {
      const logged = log.length;
      await reachProvider(refusals, origin, provider.issuer, slot);
      await refused(refusals, origin, slot, link);
      assert.match(log.slice(logged), reason);
    }
    await attacker.close();
    assert.ok(!log.includes(UNTRUSTED_AUDIENCE), "The log must not contain an audience of a token");

    for (const [slot, link, user] of [
      ["oidc", "Approve with ES384", "ES384 User"],
      ["google", "Approve with PS256", "PS256 User"],
      ["google", "Approve with ML-DSA-65", "ML-DSA User"],
      ["oidc", "Approve with a trusted audience", "Audience User"],
      ["oidc", "Approve with the second key of a shared ID", "Shared User"],
      ["oidc", "Approve as Exact User", "Exact User"],
      ["oidc", "Approve as Spaced User", "Spaced User"],
    ]) {
      const context = await browser.newContext();
      const page = await context.newPage();
      await reachProvider(page, origin, provider.issuer, slot);
      const session = async () => (await context.cookies(origin)).find((cookie) => cookie.httpOnly);
      const before = await session();
      await page.getByRole("link", { name: link, exact: true }).click();
      await page.waitForURL(`${origin}/html/verify-email`);
      await signedIn(page, user);
      await page.reload();
      await signedIn(page, user);
      const after = await session();
      assert.ok(before && after, "The session cookie must be HttpOnly");
      assert.equal(after.sameSite, "Lax");
      assert.notEqual(after.value, before.value, "Sign-in must rotate the session");
      await context.close();
    }
    assert.equal(log.split("oauth.identity.subject_outer_whitespace").length - 1, 1);
    assert.ok(!log.includes("subject-7"), "The log must not contain a subject ID");
    assert.equal(provider.counts.tokens, 14);
    assert.equal(provider.counts.jwks, 2, "Only the unusable key may cause a second JWKS request");
    assert.ok(isRunning(child), `The application stopped during the check (${child.signalCode ?? child.exitCode})`);
    console.log(
      "Chromium signed in with ES384, PS256, and ML-DSA-65 ID tokens. It also signed in with a trusted audience, a shared key ID, and two subject IDs that differ by a space. Forged tokens, tokens outside a policy, an untrusted audience, and an RSA key without an alg were refused. A repeated provider name stopped the start.",
    );
  } finally {
    await browser?.close();
    provider.close();
    if (child && isRunning(child)) {
      child.kill("SIGTERM");
      const timer = setTimeout(() => child.kill("SIGKILL"), 10000);
      await once(child, "exit");
      clearTimeout(timer);
    }
    fs.rmSync(scratch, { recursive: true, force: true });
  }
}

// Fail closed: only a completed check may exit with status 0.
process.exitCode = 1;
verify().then(
  () => {
    process.exitCode = 0;
  },
  (error) => console.error(error),
);

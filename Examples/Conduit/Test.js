const { test } = require("node:test");
const assert = require("node:assert/strict");
const { spawn, execFileSync } = require("node:child_process");
const { createInterface } = require("node:readline");
const { Readable } = require("node:stream");
const { connect } = require("node:net");
const { once } = require("node:events");

async function start(t, command, ...args) {
  const server = spawn(command, args, {
    detached: true,
    stdio: ["ignore", "pipe", "inherit"],
  });
  // The Chez launcher runs the actual listener as a child.
  t.after(() => {
    if (server.pid && server.exitCode === null) process.kill(-server.pid);
  });
  const lines = createInterface({ input: server.stdout });
  const { value } = await lines[Symbol.asyncIterator]().next();
  assert.match(value, /^Listening on http:\/\/127\.0\.0\.1:\d+\/$/);
  return new URL(value.slice("Listening on ".length));
}

test("Conduit workflow and Chez workers", { timeout: 30000 }, async (t) => {
  const url = await start(t, "build/exec/conduit-chez");
  execFileSync("build/exec/conduit-tests", [url.port], {
    timeout: 20000,
    stdio: "inherit",
  });

  const slow = connect(Number(url.port), url.hostname);
  t.after(() => slow.destroy());
  await once(slow, "connect");
  slow.write("GET / HTTP/1.1\r\nHost: localhost\r\n");
  const closed = once(slow, "close");
  // Serial accept or a GC-blocking read stalls these requests until the timeout.
  for (const path of ["/openapi.json", "/missing", "/api/tags"]) {
    const r = await fetch(new URL(path, url), {
      signal: AbortSignal.timeout(2500),
    });
    assert.equal(r.status, path === "/missing" ? 404 : 200);
    await r.text();
  }
  assert.equal(slow.destroyed, false);

  const register = async (username) => {
    const user = {
      username,
      email: `${username}@example.test`,
      password: "demo",
    };
    const r = await fetch(new URL("/api/users", url), {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ user }),
    });
    return { status: r.status, token: (await r.json()).user?.token };
  };
  const users = await Promise.all(
    Array.from({ length: 16 }, (_, i) => register(`parallel${i}`)),
  );
  assert.ok(users.every((u) => u.status === 201 && u.token));
  assert.equal(new Set(users.map((u) => u.token)).size, users.length);
  const race = await Promise.all(
    Array.from({ length: 8 }, () => register("same")),
  );
  assert.equal(race.filter((u) => u.status === 201).length, 1);
  assert.equal(race.filter((u) => u.status === 422).length, 7);
  if (process.platform === "linux" && ["x64", "arm64"].includes(process.arch)) {
    await closed;
  }
});

test("Node transport and CLI", { timeout: 30000 }, async (t) => {
  const url = await start(t, process.execPath, "build/exec/conduit-node");

  const bytes = Buffer.from(
    JSON.stringify({
      user: { username: "café", email: "c@example.test", password: "demo" },
    }),
  );
  const split = bytes.indexOf("é") + 1;
  const response = await fetch(new URL("/api/users", url), {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    duplex: "half",
    body: Readable.from([bytes.subarray(0, split), bytes.subarray(split)]),
  });
  assert.equal(response.status, 201);
  assert.equal(response.headers.get("access-control-allow-origin"), "*");
  const body = await response.text();
  const { user } = JSON.parse(body);
  assert.equal(user.username, "café");
  assert.equal(
    Number(response.headers.get("content-length")),
    Buffer.byteLength(body),
  );

  const cli = (args, input) =>
    execFileSync("build/exec/conduit-cli", args, {
      env: {
        ...process.env,
        CONDUIT_ADDR: url.host,
        CONDUIT_TOKEN: user.token,
      },
      encoding: "utf8",
      timeout: 5000,
      stdio: "pipe",
      input,
    });
  const draft = {
    title: "CLI",
    description: "Test",
    body: "Hello",
    tagList: ["a+b"],
  };
  const { article } = JSON.parse(
    cli(["publish", "-"], JSON.stringify({ article: draft })),
  );
  assert.equal(article.author.username, user.username);
  assert.deepEqual(
    JSON.parse(cli(["getArticles", "tag=a+b", "limit=1"])).articles,
    [article],
  );
  assert.equal(cli(["deleteArticlesBySlug", article.slug]), "");
  assert.throws(() => cli(["getArticlesBySlug", article.slug]), /HTTP 404/);
  assert.throws(
    () => cli(["getCommentsById", article.slug, "bad"]),
    /Invalid path parameter: id/,
  );

  const post = (body) => fetch(url, { method: "POST", body });
  assert.equal((await post(Buffer.from([0xff]))).status, 400);
  assert.equal((await post(Buffer.alloc(8 * 1024 * 1024 + 1))).status, 413);
});

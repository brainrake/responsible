const { test } = require("node:test");
const assert = require("node:assert/strict");
const { spawn, execFileSync } = require("node:child_process");
const { createInterface } = require("node:readline");
const { Readable } = require("node:stream");

// Run the same Conduit workflow against a real Node HTTP listener.
test("Node server", { timeout: 30000 }, async (t) => {
  const server = spawn(process.execPath, ["build/exec/conduit-node"], {
    stdio: ["ignore", "pipe", "inherit"],
  });
  t.after(() => server.kill());
  const lines = createInterface({ input: server.stdout });
  const { value } = await lines[Symbol.asyncIterator]().next();
  assert.match(value, /^Listening on http:\/\/127\.0\.0\.1:\d+\/$/);
  const url = new URL(value.slice("Listening on ".length));
  execFileSync("build/exec/conduit-tests", [url.port], {
    timeout: 20000,
    stdio: "inherit",
  });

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

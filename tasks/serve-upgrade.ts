/**
 * Serve the built site as a simulated multi-version Diffuse deployment, so the
 * version upgrade UI can be exercised locally.
 *
 * - `/` redirects to the version in `deno.jsonc`.
 * - `/latest/` points at a generated next version.
 * - `/artifacts.json` lists both versions.
 * - `changelog.json` comes from the normal build.
 *
 * Run `deno task build` first, then `deno task serve:upgrade`.
 */

import { extname, fromFileUrl, join, normalize } from "@std/path";
import { existsSync } from "@std/fs/exists";

const root = fromFileUrl(new URL("../", import.meta.url));
const dist = join(root, "dist");
const distPrefix = dist.endsWith("/") ? dist : `${dist}/`;

const denoConfig = Deno.readTextFileSync(join(root, "deno.jsonc"));
const currentVersion =
  /^\s*"version"\s*:\s*"([^"]+)"\s*,?\s*$/m.exec(denoConfig)?.[1] ??
    "0.0.0-dev";
const latestVersion = nextVersion(currentVersion);
const versions = new Set([currentVersion, latestVersion]);

const artifacts = {
  [`local-${currentVersion}`]: {
    cid: `bafylocal${currentVersion.replace(/\W/g, "")}`,
    version: currentVersion,
  },
  [`local-${latestVersion}`]: {
    cid: `bafylocal${latestVersion.replace(/\W/g, "")}`,
    version: latestVersion,
  },
};

const MIME_TYPES: Record<string, string> = {
  ".css": "text/css; charset=utf-8",
  ".gif": "image/gif",
  ".html": "text/html; charset=utf-8",
  ".ico": "image/x-icon",
  ".jpeg": "image/jpeg",
  ".jpg": "image/jpeg",
  ".js": "text/javascript; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".map": "application/json; charset=utf-8",
  ".md": "text/markdown; charset=utf-8",
  ".mjs": "text/javascript; charset=utf-8",
  ".png": "image/png",
  ".svg": "image/svg+xml",
  ".tile": "application/octet-stream",
  ".ttf": "font/ttf",
  ".txt": "text/plain; charset=utf-8",
  ".wasm": "application/wasm",
  ".webmanifest": "application/manifest+json",
  ".webp": "image/webp",
  ".woff": "font/woff",
  ".woff2": "font/woff2",
  ".xml": "application/xml",
  ".zip": "application/zip",
};

if (!existsSync(join(dist, "index.html"))) {
  console.error(
    "No build found in dist/. Run `deno task build` before `deno task serve:upgrade`.",
  );
  Deno.exit(1);
}

const port = Number(Deno.env.get("PORT") ?? "3001");

Deno.serve({ hostname: "127.0.0.1", port }, respond);

console.log(`
Upgrade demo running.

  Current version: v${currentVersion}
  Latest version:  v${latestVersion}

Open http://127.0.0.1:${port}/${currentVersion}/ and click the upgrade icon
near the logo to open the changelog dialog.

Run \`deno task build\` again after changing the site or CHANGELOG.md.
`);

/**
 * @param {Request} request
 * @returns {Response}
 */
function respond(request: Request): Response {
  const url = new URL(request.url);
  const pathname = decodeURIComponent(url.pathname);

  if (pathname === "/" || pathname === "") {
    return redirect(`/${currentVersion}/`);
  }

  if (pathname === "/artifacts.json") {
    return json(artifacts);
  }

  if (pathname === "/chronicle" || pathname === "/chronicle/") {
    return html(chroniclePage());
  }

  if (pathname === "/latest" || pathname === "/latest/") {
    return redirect(`/${latestVersion}/`);
  }

  if (pathname === "/latest/hash" || pathname === "/latest/hash/") {
    return redirect(`/${latestVersion}/`);
  }

  if (pathname === "/latest/changelog.json") {
    return redirect(`/${latestVersion}/changelog.json`);
  }

  const filePath = resolveVersionedFile(pathname);
  if (!filePath) return new Response("Not found", { status: 404 });

  const headers = new Headers({
    "cache-control": "no-store",
    "content-type": MIME_TYPES[extname(filePath).toLowerCase()] ??
      "application/octet-stream",
  });

  if (request.method === "HEAD") {
    return new Response(null, { headers });
  }

  return new Response(Deno.readFileSync(filePath), { headers });
}

/**
 * Strip a known version prefix from the path and resolve it inside `dist/`.
 *
 * @param {string} pathname
 * @returns {string | null}
 */
function resolveVersionedFile(pathname: string): string | null {
  const segments = pathname.split("/").filter(Boolean);
  const [version, ...rest] = segments;

  if (!version || !versions.has(version)) return null;

  let relative = rest.join("/");

  if (pathname.endsWith("/") || relative === "") {
    relative = relative ? `${relative}/index.html` : "index.html";
  } else if (!extname(relative)) {
    const asDirectory = `${relative}/index.html`;
    if (existsSync(join(dist, asDirectory))) relative = asDirectory;
  }

  if (relative.split("/").includes("..")) return null;

  const filePath = normalize(join(dist, relative));
  if (!filePath.startsWith(distPrefix)) return null;
  if (!existsSync(filePath)) return null;

  return Deno.statSync(filePath).isFile ? filePath : null;
}

/**
 * @param {string} location
 * @returns {Response}
 */
function redirect(location: string): Response {
  return new Response(null, {
    status: 302,
    headers: { "cache-control": "no-store", location },
  });
}

/**
 * @param {unknown} value
 * @returns {Response}
 */
function json(value: unknown): Response {
  return new Response(JSON.stringify(value, null, 2), {
    headers: {
      "cache-control": "no-store",
      "content-type": "application/json; charset=utf-8",
    },
  });
}

/**
 * @param {string} body
 * @returns {Response}
 */
function html(body: string): Response {
  return new Response(body, {
    headers: {
      "cache-control": "no-store",
      "content-type": "text/html; charset=utf-8",
    },
  });
}

/**
 * @returns {string}
 */
function chroniclePage(): string {
  return `<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width">
    <title>Chronicle | Diffuse (local)</title>
  </head>
  <body style="font-family: system-ui, sans-serif; margin: 3rem auto; max-width: 40rem; padding: 0 1rem;">
    <h1>Chronicle (local)</h1>
    <p>Simulated releases for testing the upgrade flow:</p>
    <ul>
      <li><a href="/${currentVersion}/">v${currentVersion}</a> — current</li>
      <li><a href="/${latestVersion}/">v${latestVersion}</a> — latest</li>
    </ul>
  </body>
</html>`;
}

/**
 * Derive a plausible next release from the package version.
 *
 * @param {string} version
 * @returns {string}
 */
function nextVersion(version: string): string {
  const alpha = /^(\d+\.\d+\.\d+)-alpha\.(\d+)$/.exec(version);
  if (alpha) return `${alpha[1]}-alpha.${Number(alpha[2]) + 1}`;

  const stable = /^(\d+)\.(\d+)\.(\d+)/.exec(version);
  if (stable) return `${stable[1]}.${Number(stable[2]) + 1}.0`;

  return `${version}-next`;
}

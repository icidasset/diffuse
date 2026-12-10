# Welcome 👋

Thanks for considering to contribute! To get started, take a look at the following items:

- **`README.md`**: Also in the root of this project, along side this file, for some general context and build instructions.
- **Explainer web page**: Important context, explains all non-technical aspects. You can either check out the [last deployed version](https://diffuse.sh/latest/), or build the version located in this repo (`deno run build` → `dist/index.html`, or alternatively: `deno run serve` and open `http://localhost:3000`)
- **Architecture docs**: Another important piece, talks about code and file/directory organisation. Located at `docs/ARCHITECTURE.md`.

## Testing the upgrade dialog locally

The upgrade button is only shown when a deployment advertises version artifacts
(`artifacts.json`). To exercise it locally, build the site and start the
simulated multi-version server:

```shell
deno task build
deno task serve:upgrade
```

Open <http://127.0.0.1:3001/> and click the upgrade icon next to the logo. The
server serves the build as the current package version and pretends the next
release is available at `/latest/`, with the generated `changelog.json` driving
the dialog. Breaking changes in `CHANGELOG.md` are prefixed with `**Breaking:**`.

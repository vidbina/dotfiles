# claude/agents/

Per-workspace deployment configs. One subdirectory per workspace alias.

```
agents/
  asabina/          Personal workspace (Asabina GmbH)
    workspace.json
  acme-corp/        Example client workspace
    workspace.json
```

## workspace.json format

```jsonc
{
  // Workspace ID — used to verify the correct workspace is targeted before any write.
  // Find it in ant auth status or the Anthropic console.
  "workspaceId": "wrkspc_01...",

  // ant CLI profile name (from ~/.config/anthropic/configs/).
  // Used to select credentials when running the deploy script.
  "antProfile": "default",

  // Allowlist of skill names to deploy to this workspace.
  // Only skills listed here are uploaded; everything else in claude/skills/ is ignored.
  // Omit skills that are not compliant or not relevant for this workspace.
  "skills": ["pair", "qsearch", "issue", "pr", "commit"],

  // Tool secrets, resolved at deploy/run time. Plain strings are literals.
  // Values with an "env" key name an environment variable whose value is
  // provided out of band (secretspec run, op run, the shell): the preferred
  // form, since it commits no store coordinates. Values with an "op" key are
  // 1Password references read with `op read`.
  "tools": {
    "linear": {
      "apiKey": { "op": "op://<vault>/<item>/<field>" }
    },
    "github": {
      "token": { "op": "op://<vault>/<item>/<field>" }
    },
    "anthropic": {
      "apiKey": { "env": "ANTHROPIC_API_KEY" }
    }
  }
}
```

A name-only `"env"` reference keeps the vault, item and field names out of the
repo, as README.org "Secrets across repositories" asks. Provide the value when
running the script, for example:

```sh
ANTHROPIC_API_KEY="$(op read 'op://<vault>/<item>/<field>')" pnpm --prefix <repo-root>/agents run deploy:skills --workspace asabina
```

An `ANTHROPIC_API_KEY`, `LINEAR_API_KEY` or `GITHUB_TOKEN` already in the
environment always wins over what `workspace.json` says.

## Discovery-based deploy (no manifest)

The deploy script matches local skills to remote ones by `display_title`, which equals
the skill `name` from `SKILL.md`. The Skills API enforces uniqueness of `display_title`
per workspace, so discovery is reliable:

1. `GET /v1/skills?source=custom` → build `{display_title → id}` map
2. For each skill in the allowlist: found → new version, not found → create

No stored ID mapping is needed. Run the deploy script:

```sh
pnpm --prefix <repo-root>/agents run deploy:skills --workspace asabina
```

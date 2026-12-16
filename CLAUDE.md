# workspaces (`ws`)

Haskell + Stack (`lts-24.70`, GHC 9.10.3). Docker-based dev sandbox: starts a long-lived container and lets you connect to it. Linux only.

## Conventions

- All user-facing CLI text (help, errors, output) is in English.
- One file per command in `src/Workspaces/Command/`, exposing only `run`.
- Errors: throw `WorkspaceError` as an exception (`orThrow`, `orThrowIO`); it is caught once in `Cli.run`. Pure functions return `Either`.
- Do not depend on `haskell-commons`: its exact pins conflict with `lts-24.70`. Copy what is needed (`makeInfo`, `parseArgs` already live in `Options.hs`).
- Use `subparser`, not `hsubparser`, or `-h,--help` shows up twice.
- Add an explicit type signature to local helpers; the project compiles with `-Wall` and `OverloadedRecordDot`.

## Testing

- `stack test` covers the pure code (hspec).
- For end-to-end checks against Docker, run `ws` with an isolated `HOME` so `~/.ws` and `~/.config/ws` are not touched, and clean up containers and images afterwards.

## Git

- Commit only when asked. Commits are GPG-signed; if signing times out, ask the user to unlock it and retry. Never use `--no-gpg-sign`.
- `PLAN.md` is local only (listed in `.git/info/exclude`). Never commit it.
- Releases go through the `release.yml` workflow (input: version). Do not bump `package.yaml` by hand.

## Working with the user

The user wants to stay involved in the core code and to learn Haskell. Explain non-obvious constructs and propose changes before making large ones.

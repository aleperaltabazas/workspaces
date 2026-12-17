# workspaces

`ws` creates development sandboxes on top of Docker. A workspace is a long-lived
container with your directories mounted in it: start it, open a shell, install
whatever you need, and stop it when you are done.

## Requirements

- Linux (x86_64 for the prebuilt binary)
- Docker, usable by your user without `sudo`

## Installation

### Prebuilt binary

```bash
base=https://github.com/aleperaltabazas/workspaces/releases/latest/download
curl -fLO "$base/ws-linux-x86_64"
curl -fLO "$base/ws-linux-x86_64.sha256"
sha256sum -c ws-linux-x86_64.sha256
install -Dm755 ws-linux-x86_64 ~/.local/bin/ws
```

Make sure `~/.local/bin` is in your `PATH`.

### From source

You need [Stack](https://docs.haskellstack.org/).

```bash
git clone https://github.com/aleperaltabazas/workspaces
cd workspaces
stack install    # installs ws into ~/.local/bin
```

## Quick start

```bash
ws new my-game ~/code/my-game    # mounted at /workspace/my-game
ws start my-game
ws bash my-game
ws stop my-game
```

The first `ws new` builds the base image, so it takes a few minutes.

Run `ws new` with no arguments to be asked instead: the name, the template (if you
have any), and the mounts one by one. For mounts, type to filter the directories
below the current one (inside a git repository, what git ignores is left out), or
start with `/` or `~` to browse absolute paths, where nothing is left out. ↑/↓ move;
in the name and in the filter, ←/→, Home/End (or Ctrl-A/Ctrl-E) and Delete edit in place;
Enter picks, Esc cancels. Each mount asks for its mode (`rw`, `ro` or `copy`), and
you finish the list with `(done)`. Before creating anything it prints the equivalent
`ws new ...` command so you can repeat it without the questions. Mounts picked this
way go to the default destination, `/workspace/<folder>`; use the flags form to
choose another.

Inside the workspace you have your host username, UID and GID, and passwordless
`sudo`. The base image is Ubuntu 24.04 with `git` and `curl`.

## Commands

| Command | What it does |
|---|---|
| `ws new NAME [-t TEMPLATE] [MOUNT...]` | Create a workspace |
| `ws new` | Create a workspace interactively (see below) |
| `ws start NAME` | Start it |
| `ws stop NAME` | Stop it |
| `ws bash NAME` | Open a shell inside (must be running) |
| `ws run NAME "COMMAND"` | Run a command line inside (must be running) |
| `ws mount [-f] NAME MOUNT...` | Add mounts (must be stopped) |
| `ws ls`, `ws list` | List workspaces |
| `ws ps` | List running workspaces |
| `ws rm NAME`, `ws remove NAME` | Delete a workspace (must be stopped) |
| `ws template new NAME [-t PARENT] --script FILE` | Build a template |
| `ws template ls` | List templates |
| `ws template rm NAME` | Delete a template |

Names may contain lowercase letters, digits and hyphens.

`ws run` takes the command line as a single argument and exits with its status.
The base image ships without apt lists, so update them before installing:

```bash
ws run my-game "sudo apt-get update && sudo apt-get install -y jq"
```

## Mounts

A mount is written `PATH[:DEST][:MODE]`.

- Without `DEST`, the path is mounted at `/workspace/<name of the path>`.
- A relative `DEST` is placed under `/workspace`.
- `~` in `DEST` means your home inside the workspace.

| Mode | Behaviour |
|---|---|
| `rw` (default) | Shared with the host, writable |
| `ro` | Shared with the host, read-only |
| `copy` | Copied into the workspace each time it starts |

```bash
ws new my-game src/assets game/assets:game-assets docs:/opt/docs:ro
```

Two mounts cannot share a destination. `ws mount` refuses to take a destination
that is already in use unless you pass `-f`.

Docker cannot change the mounts of a container, so `ws mount` saves it as an
image and creates it again. What you installed is kept.

### Global mounts

Mounts listed in `~/.config/ws/config.yaml` are added to every workspace:

```yaml
mounts:
  - ~/.gitconfig:~/.gitconfig:copy
  - ~/scripts:/opt/scripts:ro
```

- Paths must be absolute or start with `~`.
- Changes apply to existing workspaces the next time they are started.
- A workspace's own mount wins over a global one at the same destination.

Use `copy` for single files that programs rewrite, such as `.gitconfig`. A bind
mounted file cannot be replaced from inside, and the workspace keeps seeing the
old file if the host replaces it. Changes made to a copy never reach the host,
and are overwritten on the next start.

## Templates

A template is an image with your tools already installed, so that new
workspaces do not have to install them again.

```bash
cat > java.sh <<'SCRIPT'
apt-get update
apt-get install -y openjdk-21-jdk
SCRIPT

ws template new java-21 --script java.sh
ws new my-game -t java-21 ~/code/my-game
```

The script runs as root with `bash -e`. `WS_USER` holds your username, for
steps that belong to your user:

```bash
su - "$WS_USER" -c 'mkdir -p ~/tools'
```

Use `-t` to build a template on top of another one:

```bash
ws template new java-gradle -t java-21 --script gradle.sh
```

A template does not follow later changes to its parent or to the base image.
Remove it and create it again to update it.

## Where things live

| What | Where |
|---|---|
| Workspace list | `~/.ws/workspaces.json` |
| Configuration | `~/.config/ws/config.yaml` |
| Images | `ws-base`, `ws-template`, `ws-workspace` |

## Limitations

- Mount paths cannot contain `:` or `,`.
- Docker creates missing parent directories of a mount destination as `root`.
- There is no command to remove a mount.
- A workspace is not a hard security boundary: it has `sudo`, and anything
  mounted as `rw` can be modified from inside.

## Development

```bash
stack build
stack test
```

To publish a release, run the **Release** workflow from the Actions tab and give
it the version, such as `1.2.0`. It tests and builds, commits the version bump,
tags `v1.2.0` and publishes the release with the binary attached.

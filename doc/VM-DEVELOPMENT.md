# Development in virtual machines

Every build, test and proof runs VM-first: `./uv` starts a NixOS virtual
machine with the full toolchain, runs the command there and shuts it down. The
host needs only QEMU, Go and a few small tools ([quickstart](QUICKSTART.md)).
This gives every developer the same compiler, and keeps build steps away from
the host's files.

## How a command runs

```
Host                                  Virtual machine
source tree (ext2 image, read-only)   /dev/vdb -> /mnt/src, copied to /work/umbravox
build cache (qcow2, kept)             /dev/vdc -> /cache
build/vm-output/ (shared folder)      /output
```

The machine's own disk is a temporary overlay: nothing you change inside
survives, except the build cache and what you copy to `/output`.

After a command, the host has:

| File | Content |
|---|---|
| `build/vm-output/vm-exec.log` | full output |
| `build/vm-output/vm-exec-status` | exit status |

Check these rather than the exit code of `./uv` alone.

## Images

| Image | Made by | Used by | Size |
|---|---|---|---|
| Builder | downloaded, checked against a pinned SHA-256 | the image builds | 1.7 GB |
| Development | `./uv vm build-image` | `build`, `test`, `verify`, `exec`, `dev` | 10 GB (29 GB apparent) |
| Runtime | `./uv vm build-runtime-image` | `./uv run` | 0.8 GB |
| Test network | `./uv vm build-testnet-image` | `./uv vm testnet` | 1.4 GB |

A first build of the development image takes about an hour and needs about
82 GB of free disk space while it runs. The command checks this before it
starts.

The images are built from four layers, each adding to the one before:

| Layer | Adds |
|---|---|
| `nix/tiers/base.nix` | shell, disks, running a program |
| `nix/tiers/network.nix` | network setup, curl |
| `nix/tiers/builder.nix` | Nix |
| `nix/tiers/dev.nix` | GHC, Cabal, GCC, Go, F*, Z3, Coq and debugging tools |

## Memory and processors

A machine gets half of the host's memory and processors. To set them yourself:

```bash
UMBRAVOX_VM_MEM_MB=8192 UMBRAVOX_VM_CORES=2 ./uv build
```

## Network

The development machine has no network. Machines that need one, such as the
image builder, may reach only the hosts allowed in `conf/`; a proxy on the host
enforces this.

## Working inside

```bash
./uv dev            # shell on the serial console (as root)
./uv dev --gui      # the same in a window
./uv exec -- COMMAND
```

The source is in `/work/umbravox`. Leave with `poweroff`. `./uv exec` does not
keep nested quotes; put longer commands into a script and run that.

## Two jobs at once

One checkout runs one machine at a time. For a second job, add a git worktree
inside `build/`, which git ignores, and share the development image:

```bash
git worktree add --detach build/worktrees/second HEAD
mkdir -p build/worktrees/second/build/vm
ln -s "$PWD/build/vm/image" build/worktrees/second/build/vm/image
```

Do not rebuild or remove the image while the other worktree has a job.

## Problems

**"/dev/kvm not found" or permission denied.** Enable virtualization in the
firmware, and add your user to the `kvm` group: `sudo usermod -aG kvm $USER`.
Then log in again.

**"VM image not found".** Run `./uv vm build-image`.

**"another stateful command holds this checkout lock".** A job is still
running in this checkout.

**A change to C compiler options has no effect.** Run `./uv clean` to drop the
build cache.

**The disk is full.** `./uv vm info` shows what each image and cache uses.
`./uv vm clean-image --scratch` removes the builder's temporary disk. Do not
remove files while a job runs.

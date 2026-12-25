# Developer quickstart

**UmbraVOX has not been independently verified.**
**No outside experts have checked its security yet.**

To use an installed package, read the [user guide](USER-GUIDE.md) instead.

## What you need

- Linux on x86-64 with KVM (`/dev/kvm` accessible to your user)
- QEMU (`qemu-system-x86_64`, `qemu-img`), Bash, flock, tar, Git and curl
- `genext2fs`
- Go 1.26
- about 82 GB of free disk space for the first image build

No Haskell compiler, C compiler or Nix is needed on the host. All of that runs
inside virtual machines, and nothing is written outside the project directory.

## Build and test

```bash
./uv vm build-image   # once: downloads a verified builder, builds the development image
./uv build            # compiles and writes the package to dist/
./uv test             # the required tests, in groups
./uv check            # static checks
./uv help             # every command
```

Building the image takes about an hour the first time.

**Read the log, not only the exit code.** The output of the last command that
ran in the VM is in `build/vm-output/vm-exec.log`, and its exit status in
`build/vm-output/vm-exec-status`.

One checkout runs one VM job at a time. A second job is refused, not queued.

## The package

`./uv build` compiles the release profile and writes to `dist/`:

- `linux-x86_64/umbravox-<version>-linux-x86_64-strict.tar.gz`
- `SHA256SUMS`
- `BUILD-MANIFEST.json`: source commit, toolchain, digests and smoke checks

A failed build leaves no `dist/`. The package is an unsigned development
build; nothing is signed or published by a build. To try it:

```bash
tar -xzf umbravox-<version>-linux-x86_64-strict.tar.gz
umbravox-<version>-linux-x86_64-strict/bin/umbravox --version
```

For development, keep the data in the project:
`bin/umbravox --data .umbravox-data`.

## Other commands

| Command | Purpose |
|---|---|
| `./uv dev` | shell in the development VM |
| `./uv exec -- COMMAND` | run one command in the VM |
| `./uv test NAME` | one suite or group |
| `./uv verify` | check the F* proofs (hours) |
| `./uv dist reproducible` | build again and compare the packages |
| `./uv clean` | remove build outputs; `--all` also removes the images |

`./uv clean --all` never removes user data. The commands `./uv test e2e`,
`./uv test ephemeral`, `./uv test deferred`, `./uv check pre-release` and
`./uv release linux` are not implemented: they print `BLOCKED` and fail.

## Next

[Architecture](ARCHITECTURE.md), [testing](TESTING.md),
[VM development](VM-DEVELOPMENT.md) and [releases](RELEASES.md).

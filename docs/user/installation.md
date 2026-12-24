# Installation

## Prerequisites

The Moog command-line-interface (CLI) can run on Linux and MacOS.

## Installing Moog's CLI

The recommended way for end-users to install the Moog CLI is to download the
pre-built binaries for your platform from the [releases page](https://github.com/cardano-foundation/moog/releases).
Each release ships, for the `moog` CLI (and separately for `moog-agent` and
`moog-oracle`):

- statically linked Linux tarballs: `moog-<version>-x86_64-linux-musl.tar.gz`
  and `moog-<version>-aarch64-linux-musl.tar.gz`
- Linux packages: `.AppImage`, `.deb` and `.rpm` for both architectures (of the
  releases already published, only v2.0.1 carries a `.deb` and an `.rpm`)
- a macOS tarball: `moog-<version>-aarch64-darwin.tar.gz`

### DEB and RPM

v2.0.1 is the facts-only client. The deployed service still runs 0.5.1.x, so
for work against it use a 0.5.1.x release instead.

On x86_64:

```bash
v=2.0.1
base=https://github.com/cardano-foundation/moog/releases/download/v$v

# Debian / Ubuntu
curl -LO "$base/moog-$v-x86_64-linux.deb"
sudo dpkg -i "moog-$v-x86_64-linux.deb"

# Fedora / RHEL
curl -LO "$base/moog-$v-x86_64-linux.rpm"
sudo rpm -U --nosignature "moog-$v-x86_64-linux.rpm"
```

On aarch64 the file names end in `aarch64-linux`. `moog-agent` and
`moog-oracle` are installed the same way, under their own names.

Only root can change what these packages install. An earlier package is
replaced by installing the new one over it.

Alternatively, if you are a Nix user you may run the CLI directly from the official repository:

```bash
nix shell github:cardano-foundation/moog#moog
```

For additional ways, see the CONTRIBUTING files in the [source repository](https://github.com/cardano-foundation/moog).

After installation, you should be able to run:

```
moog --help
```

If this prints out Moog's CLI help, you have successfully installed the CLI.

### Optional CLI features

You can enable bash completion for the `moog` command by adding the following
line to your `.bashrc` or `.bash_profile` file:

```bash
source <(moog --bash-completion-script "$(which moog)")
```

```asciinema-player
{ "file": "assets/video/shell-completions.cast"
, "mkap_theme": "none"
, "cols": 100
}
```

You can have a pretty output (not valid JSON,  but easier to read) by passing
`--pretty` switch or setting the `MOOG_PRETTY` environment variable to any
value:

> Be careful that, in general, `| jq`, will not work with this setting.

```bash
export MOOG_PRETTY=1
```

For scripting purposes you can disable the pretty effect of the env-var by
passing `--no-pretty` switch.

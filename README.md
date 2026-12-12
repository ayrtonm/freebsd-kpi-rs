# FreeBSD Rust KPI

This repo contains the KPI crate (i.e. library) and makefiles for using rust in the FreeBSD kernel.
It roughly mirrors a subset of the C KPIs and is tested with amd64 and aarch64 on [src](https://cgit.freebsd.org/src/)
tip-of-tree and the `releng/15.1` branch. It's currently used for my out-of-tree [virtio sound driver](https://github.com/ayrtonm/freebsd-src/tree/virtio_snd)
and various [Apple Silicon drivers](https://github.com/ayrtonm/freebsd-src/tree/apple) and is
intended as an on-ramp for developers that want to try rust in the kernel. Rust avoids so many of
the issues with C that can easily become vulnerabilities, but getting started is not always easy so
please [open an issue](https://github.com/ayrtonm/freebsd-kpi-rs/issues/new) if you are unsure how
to do something or want help with your particular use-case.

## Stability

Spending time writing code is obviously a risk if a developer can't rely on being able to build it
in the future. To eventually provide as much stability as the C KPI, this crate only depends on the
rust [core library](https://doc.rust-lang.org/core/) which is part of the rust [compiler repo](https://github.com/rust-lang/rust/).
To avoid tying KPI stability to the wider rust ecosystem using third-party code (e.g. crates.io) is
unsupported and adding support for it or cargo will **not** be considered. The makefile build flags
also forbid unstable language features and APIs. This means kernel rust code is expected to build
with any future rust compiler supporting the [2024 edition](https://doc.rust-lang.org/edition-guide/editions/index.html)
and the only potential source of breakage is changes to the C KPI. Developers also do not have to
update the compiler on any particular cadence and can largely ignore rustc's 6 week release cycle.

## Installing rust and build tools

Using rust in the kernel requires `rustc`, [`bindgen`](https://rust-lang.github.io/rust-bindgen/)
and the [`rust-src` component](https://rust-lang.github.io/rustup/concepts/components.html). The
suggested way of getting these is `pkg` on FreeBSD hosts and `rustup` on Linux/MacOS. The exact
rustc version doesn't matter as long as it's new enough. If you care about exactly what this means
see the Toolchain version section below.

### Setup via `pkg`

On a FreeBSD host run

```
pkg install rust
pkg install rust-bindgen-cli
```

The first command installs `rustc` from ports which includes the `rust-src` component.

### Setup via `rustup`

On a Linux/MacOS host first use [`rustup`](https://rustup.rs/) to install `rustc`. Then run

```
rustup component add rust-src
cargo install bindgen-cli
```

## Set up the repos

First clone this repo into `sys/rust` under your FreeBSD src directory. Building for FreeBSD 15.1 is
generally easiest so checkout the `releng/15.1` branch in src. This repo uses its `main` branch for
both 15.1 and tip-of-tree.

```
cd /path/to/src
git checkout releng/15.1
git clone https://github.com/ayrtonm/freebsd-kpi-rs sys/rust
```

## Building rust kernel modules

To build the [demo modules](demos/) in this repo first set environment variables for `RUSTC` and
`BINDGEN`. `RUSTFMT` can optionally be set to ensure bindgen produces legible output. The commands
above install it along with the `rustc` package.

```
export RUSTC=`which rustc`
export BINDGEN=`which bindgen`
export RUSTFMT=`which rustfmt`
```

Then run [`make buildkernel`](https://docs.freebsd.org/en/books/handbook/kernelconfig/#kernelconfig-building)
with `LOCAL_MODULES_DIR` and `LOCAL_MODULES`.

```
make -j8 buildkernel KERNCONF=GENERIC TARGET=amd64 TARGET_ARCH=amd64 \
    LOCAL_MODULES="hello_world cmd_runner" \
    LOCAL_MODULES_DIR="/path/to/src/sys/rust/demos"
```

`MODULES_OVERRIDE=""` can also be passed in to avoid rebuilding all other modules and speed up the
build. To build just `virtio_snd.ko` from [my branch](https://github.com/ayrtonm/freebsd-src/tree/virtio_snd)
use `MODULES_OVERRIDE="virtio/sound"`. For builds on non-FreeBSD hosts use the same environment
variables/arguments, but run `src/tools/build/make.py` instead as described in its [wiki page](https://wiki.freebsd.org/BuildingOnNonFreeBSD).
See this repo's CI workflow files for concrete examples of building on x86 Linux and cross-building
for aarch64.

Modules are loaded and unloaded normally with
```
kldload ./path/to/cmd_runner.ko
kldunload ./path/to/cmd_runner.ko
```

If testing in QEMU, but building on the host here's one option to easily transfer the modules to the
FreeBSD guest.

```
# On the host
python3 -m http.server 8080 -d /path/to/your/kernel/modules/dir/

# In the FreeBSD guest
fetch http://10.0.2.2:8080/your_kernel_module.ko
```

## Building rust into the kernel

Building rust into the kernel requires a patch so [`config(8)`](https://man.freebsd.org/cgi/man.cgi?config(8))
can generate make rules for rust source files.

```
cd /path/to/src
git apply sys/rust/patches/config_rust_support.diff
```

Then build `kernel-toolchain` to make sure the build uses the updated `config(8)`.

```
make -j8 kernel-toolchain TARGET=amd64 TARGET_ARCH=amd64
```

To optionally verify the patched version was built run the updated version (located in the build
dir under `tmp/legacy/bin`) with `config -V`. This should show version 600019.

To build just set the environment variables for `RUSTC` and `BINDGEN` and run `make buildkernel`
normally. See [getting_started.md](docs/getting_started.md) for how to add rust source files to the
build. A successful build will produce the artifacts listed [here](docs/build_artifacts.md).

## Docs

Documentation generated by `cargo doc` is hosted on github pages.

- https://ayrtonm.github.io/freebsd-kpi-rs/aarch64-unknown-linux-gnu/doc/kpi/index.html
- https://ayrtonm.github.io/freebsd-kpi-rs/x86_64-unknown-linux-gnu/doc/kpi/index.html

To generate them locally see [kpi/Cargo.toml](kpi/Cargo.toml). You'll need to run a build and
replace one of the two checked-in bindings files in the `kpi/` directory with the new `bindings.rs`.

## Toolchain version

The instructions above install the latest stable `rustc` version available on ports or via rustup.
However, if you need to use an older compiler version the minimum supported rust version (MSRV) is
rustc 1.89.0 (based off the core library APIs the KPI crate uses). There aren't hard constraints for
this MSRV so it could easily be lowered to rustc 1.85.0 (the lowest version supporting edition 2024)
with a few tweaks to this crate.

Note that a core API stabilized in version X might differ on an older rustc version. The
[core docs](https://doc.rust-lang.org/core/) state which version each function was stabilized in,
but for experimenting with rust in the kernel it doesn't really matter. The commands above give a
different version each 6 weeks so if enough developers start using this it would be good to create a
ports rustc package with a pinned version. The longer term solution that would allow bootstrapping
from C is to use [mrustc](https://github.com/thepowersgang/mrustc) (a rust compiler written in
C++) to bootstrap a specific version of rustc from source. The choice of versions is again flexible,
but it'd be good to try to [match src's clang version](https://doc.rust-lang.org/rustc/linker-plugin-lto.html#toolchain-compatibility)
to permit cross-language LTO. For a shorter process using mrustc directly is also an option though
its README says it has "terrible error messages" as it's mainly intended for bootstrapping rustc.

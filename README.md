# rose
Persistent capability-based kernel

Website: [rose-os.org](https://rose-os.org)


## Screenshots

<img width="1533" height="862" alt="image" src="https://github.com/user-attachments/assets/29a0e7d7-cd43-416d-9e61-4a6231772de7" />

Trellis window manager in grid mode.  This works like XMonad, down to having extensions written in Haskell.  Playing Zork instead of working on the bottom right.

The pretty rose is the default mouse pointer.

<img width="1537" height="860" alt="image" src="https://github.com/user-attachments/assets/19b2f258-32cc-4fef-bfe1-926835248748" />

Switched to tall layout so I can examine the Trellis Haskell bindings.

<img width="1535" height="862" alt="image" src="https://github.com/user-attachments/assets/ea346e1f-e510-4989-9b6b-c0f939f85b50" />

Another session, demonstrating the typed pipes on the left, and setting up the toolbar on the bottom right.

<img width="1538" height="857" alt="image" src="https://github.com/user-attachments/assets/4440c17a-7c96-4ad5-9a80-782e9e0262a5" />

On the right, we copy a file from an http path.  On the left, we build and run it using the Hac Ada compiler.

## Requirements

Rose builds with gcc 15 or gcc 16: on Fedora 43 (gcc 15), and on Fedora 44
and 45 (gcc 16).  CI builds and boot-tests with gcc 16, and checks that the
build still works with gcc 15.  The run-time system is built from the GNAT
sources, which `rts/kernel/copy-runtime.sh` and `rts/user/create-sources.sh`
copy from the installed compiler: `rts/user/gnat-units` lists the units
that both versions have, and `gnat-units-15` and `gnat-units-16` those that
only one has.  Rose's own versions of some units are based on gcc 15's, and
build with both.  Other versions of gcc ship different run-time units, so
the build fails with them.  Elsewhere, build in a container (see
[Building in a container](#building-in-a-container)).
`make check-env` checks that everything the build needs is installed, and
`clean-build.sh` runs it first.
The build fetches the tz database from IANA, at the release that the
Makefile pins, for the time zones in the library (ADR 0079); `zic`, from
glibc, compiles it. To build without the network, put that release at the
path that `TZDATA_TARBALL` names, `build/tzdata/tzdata<release>.tar.gz`.

The build scripts assume Fedora's file layout.  Install these packages,
which include Fedora's GNAT and gprbuild, and QEMU to boot the result:

```
sudo dnf install git-core make gcc gcc-gnat gprbuild binutils findutils gawk \
    sed python3 python3-pyyaml xorriso grub2-tools grub2-tools-extra \
    grub2-pc-modules mtools qemu-img qemu-system-x86-core curl unzip
```

Install [Alire](https://alire.ada.dev) as well, to build idle (see below).
To test under Bochs too, install bochs and run `sh bochs/run-bochs.sh`, or
`scripts/test-bochs`, which installs Rose from `images/i686/rose.iso` under Bochs
with no display, logs in and runs the self tests (about half an hour).

`clean-build.sh --book` also builds the book, as PDF with pdflatex and as
HTML with make4ht, which needs:

```
sudo dnf install texlive-latex texlive-lm texlive-tools texlive-booktabs \
    texlive-xcolor texlive-hyperref texlive-listings texlive-upquote \
    texlive-make4ht texlive-tex4ht librsvg2-tools
```

## Build

Rose's interfaces are written in IDL and compiled to Ada by
[idle](https://github.com/blancolioni/idle), which isn't on Alire yet, so you
build it first.  idle needs [syn](https://github.com/blancolioni/syn) next to
it.  Build idle with the gcc that builds Rose: built with Fedora's GNAT, it
needs that version's shared GNAT library to run.

```
git clone --recurse-submodules https://github.com/blancolioni/rose.git
cd rose
git clone https://github.com/blancolioni/syn
git clone https://github.com/blancolioni/idle
(cd idle; alr build)
IDLE=$PWD/idle/bin/idle sh ./clean-build.sh
```

The sources of HAC, the HAC Ada Compiler, are a git submodule,
`src/utilities/hac/hac`, from the `rose` branch of
[blancolioni/hac](https://github.com/blancolioni/hac) (#1332).  In a
checkout made without `--recurse-submodules`, fetch them with
`git submodule update --init`, and after a pull that moves the submodule,
`git submodule update` checks out the commit that Rose names.  The
build needs them: they are the `hac` command, and `make test-host` also
builds HAC for the host and runs its tests.

A bootable iso is created in the images directory.  `make test` boots it
under QEMU, runs the self tests, and checks the checkpoint log; it needs
`qemu-system-x86`.  `make hdd` creates a blank hard disk image there too, and
`make all` builds everything, including the book.

The scripts in `qemu` and `bochs` use the disk `images/ARCH/rose-hd0.img`, which
`make hdd` makes (`qemu/init-qemu.sh` makes it if it isn't there), and write
their serial output to `logs`.  The QEMU scripts give the guest a virtio
network card on QEMU's user-mode network, which needs no setup on the host.

`clean-build.sh` runs `make -j` with a job for each processor (set `JOBS` to
change that), and so can you.  `make` builds the run-time systems if they are
missing, but doesn't rebuild them when their sources change: `make rts` does
that.

The drivers and the utilities are built with run-time checks: range, index and
overflow checks, and assertions.  `ROSE_CHECKS=unchecked make` builds them
without any, as they were built before, which makes them 1% to 6% smaller.

Rose is built for x86_64 by default.  `make ARCH=i686` builds it for
i686 instead, and `ARCH=i686 make test` tests that build.  A tree holds
both architectures' builds at once (#2205): everything a build makes
is below the architecture, in `build/ARCH`, `images/ARCH` (the ISO is
`images/ARCH/rose.iso`), and each program's `build/ARCH`, so building one
leaves the other's alone, and the two architectures' tests can run at the
same time.

### Building in a container

On a system without gcc 15 or 16, or without the packages above, build in a
container instead.  `scripts/make-build-container`, run from the top of the
tree, makes a Fedora 44 container called `rose-build`, installs the packages
and Alire in it, and builds idle and Syn there, from GitHub.  It needs only
podman or docker on the host.  `scripts/container-build` then runs a build
in it:

```
scripts/make-build-container
scripts/container-build                 # ./clean-build.sh
scripts/container-build make test
```

The container mounts the directory above the tree at the same path, so a
git worktree next to the tree builds in it too: run `container-build` from
the worktree.  Both scripts take another name for the container
(`make-build-container NAME`, `container-build -c NAME`), and
`make-build-container --replace` makes it again, for a newer idle, say.
`CONTAINER_ENGINE` chooses podman or docker (podman if it is installed).
Under docker, builds run as your own user, so that the files they write in
the tree are yours.  Set `ROSE_TEST_DIR` to a directory inside the mount to
keep the boot tests' work directories where the host can see them.

## Status

Rose boots, launches various services, and
reformats the hard drive.  It is therefore not what 
you would call ready for production.

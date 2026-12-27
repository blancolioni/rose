# The architecture that Rose is built for (#1790, ADR 0069), for the
# scripts: ARCH from the environment, x86_64 by default, and what follows
# from it.  Source it; it sets ARCH, QEMU_SYSTEM, MIN_MEMORY and
# FIXTURE_SUFFIX.

ARCH=${ARCH:-x86_64}

# MIN_MEMORY is the least memory, in MB, that Rose runs in on ARCH, as
# Rose.Limits.Min_Memory_MB has it: the boot tests give QEMU that much
# (#1769). It is 96 on i686 since #2358.
#
# FIXTURE_SUFFIX goes after the version in the name of a release's restore
# fixture, rose-VERSION$FIXTURE_SUFFIX-hd0.qcow2 (make-restore-fixture),
# since a checkpoint belongs to one architecture (ADR 0069 decision 6).
# The i686 fixture has none, as those that releases have already.

case "$ARCH" in
    i686) QEMU_SYSTEM=qemu-system-i386; MIN_MEMORY=96; FIXTURE_SUFFIX= ;;
    x86_64)
        QEMU_SYSTEM=qemu-system-x86_64; MIN_MEMORY=128
        FIXTURE_SUFFIX=-x86_64
        ;;
    *)
        echo "unknown ARCH $ARCH" >&2
        exit 2
        ;;
esac

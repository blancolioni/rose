# The architecture that Rose is built for (#1790, ADR 0069), for the
# scripts: ARCH from the environment, i686 by default, and what follows
# from it.  Source it; it sets ARCH, QEMU_SYSTEM and MIN_MEMORY.

ARCH=${ARCH:-i686}

# MIN_MEMORY is the least memory, in MB, that Rose runs in on ARCH, as
# Rose.Limits.Min_Memory_MB has it: the boot tests give QEMU that much
# (#1769).

case "$ARCH" in
    i686) QEMU_SYSTEM=qemu-system-i386; MIN_MEMORY=64 ;;
    x86_64) QEMU_SYSTEM=qemu-system-x86_64; MIN_MEMORY=128 ;;
    *)
        echo "unknown ARCH $ARCH" >&2
        exit 2
        ;;
esac

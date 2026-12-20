# The tools that the build runs, for the scripts that run them and for
# check-env to check.  Source it from the top of the tree.  Each can be set
# in the environment, for another distribution's names and paths.
IDLE=${IDLE:-idle}
GRUB_MKRESCUE=${GRUB_MKRESCUE:-grub2-mkrescue}
GRUB_MKIMAGE=${GRUB_MKIMAGE:-grub2-mkimage}
GRUB_DIR=${GRUB_DIR:-/usr/lib/grub/i386-pc}
# i386-pc is GRUB's platform for booting from a PC's BIOS, and it is the
# same for i686 and x86_64: GRUB starts the kernel in 32-bit protected
# mode, and an x86_64 kernel's boot.s moves to long mode itself (ADR 0069,
# #185).
GRUB_FONT=${GRUB_FONT:-/usr/share/grub/unicode.pf2}

# Rose's version and name, from Rose.Version, as the GRUB menus show it:
# "0.4.0-dev (genki)".
ROSE_VERSION="$(sed -n 's/.*Version_String *: constant String := "\(.*\)";/\1/p' \
    src/base/rose-version.ads) ($(sed -n 's/.*Version_Name *: constant String := "\(.*\)";/\1/p' \
    src/base/rose-version.ads))"

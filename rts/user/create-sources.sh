#!/bin/sh
. ../../scripts/arch.sh
OS=rose
TARGET=$ARCH-$OS
DIRS="src/adainclude ../../src/base ../../src/library/capabilities ../../src/library/kernelapi/system-calls ../../src/library/kernelapi/system-calls-user ../../src/library/kernelapi/arch/$ARCH"

# The GNAT units that the RTS takes unchanged from the installed GCC: those
# listed in gnat-units (#416), in gnat-units-15 or gnat-units-16 for the
# units that only that version of GCC has (#1412), and in gnat-units-ARCH,
# if there is one, for those that only that architecture needs (#1765).

GCC_MAJOR=`gcc -dumpversion | cut -d. -f1`
[ -f gnat-units-$GCC_MAJOR ] || {
    echo "create-sources.sh: gcc is version $GCC_MAJOR; Rose builds with gcc 15 or 16" >&2
    exit 1
}
GNAT_INCLUDE=`gcc -print-file-name=adainclude`
mkdir -p build/$TARGET/gnat-src
ARCH_UNITS=
[ -f gnat-units-$ARCH ] && ARCH_UNITS=gnat-units-$ARCH
for file in `cat gnat-units gnat-units-$GCC_MAJOR $ARCH_UNITS | grep -v '^#'`
do
    cp $GNAT_INCLUDE/$file build/$TARGET/gnat-src/ || exit 1
done
chmod 644 build/$TARGET/gnat-src/*
DIRS="$DIRS build/$TARGET/gnat-src"

# The generated interface packages that the RTS uses, from the user target
# (#538): only their top-level specs, because every unit in the RTS's
# source directories goes into the library. Process needs the specs of
# its parents, and of the interfaces that its operations name, and
# Rose.Streams those of Reader and Writer (#727). Programs
# built with the RTS get these specs from rose_rts.gpr (#1080).
#
# They come from the one idle run over every interface that the user
# target's interface library is built from (#1067), which leaves them out.
# They are copied, not linked, so that they stay as the RTS was built with
# them when an interface changes, until the RTS is built again.

INTERFACES="processes-process processes-heap caps-cap_set processes-segment
    processes-server processes-process_control caps-cap storage-region
    storage-region_access
    streams-reader streams-writer storage-bank storage-dependent
    common-resource processes-signalled processes-restorable"
GENERATED=../../build/$ARCH/user/interfaces/generated
sh ../../scripts/generate-user-interfaces || exit 1
mkdir -p build/$TARGET/interfaces
rm -f build/$TARGET/interfaces/*.ads
# The interfaces' groups (ADR 0034), whose empty packages idle writes
# with them, are copied too.
IDL_GROUPS="caps common processes storage streams"
for name in $IDL_GROUPS $INTERFACES
do
    cp $GENERATED/rose-interfaces-$name.ads build/$TARGET/interfaces/ || exit 1
done
DIRS="$DIRS build/$TARGET/interfaces"

for src in $DIRS
do
    for file in $src/*.ad[bs]
    do
	ln -s `pwd`/$file build/$TARGET/adainclude/$(basename $file)
    done
done

# The RTS's own units: every source in adainclude that is not one of GNAT's
# predefined units, whose file names gprbuild knows. rose_rts.gpr lists
# them, so that the programs' builds find them in a project (#1080).

GNAT_NAMES='^[agis]-|^(ada|gnat|interfac|system)\.ads$'
ls build/$TARGET/adainclude | grep -vE "$GNAT_NAMES" > build/$TARGET/rose-units.lst

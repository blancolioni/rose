#!/bin/sh
. ../../scripts/arch.sh
set -e
GNAT_INCLUDE=`gcc -print-file-name=adainclude`
for f in "ada.ads" "a-unccon.ads" "a-uncdea.ads" "gnat.ads" "g-souinf.ads" \
   interfac.ads s-atacco.adb s-atacco.ads s-maccod.ads s-stoele.adb \
   s-stoele.ads i-c.ads s-addima.ads s-addope.ads s-imgint.ads \
   s-unstyp.ads
do
    mkdir -p ./gnat-src
    rm -f ./gnat-src/$f
    cp $GNAT_INCLUDE/$f ./gnat-src
    rm -f ./build/$ARCH/adainclude/$f
    ln -s `pwd`/gnat-src/$f `pwd`/build/$ARCH/adainclude/$f
done
# One system.ads for every architecture: its sizes come from Standard
# (#1764).  It goes in adainclude, where --RTS looks for it.
cp custom/adainclude/system.ads ./build/$ARCH/adainclude

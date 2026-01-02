#!/bin/csh
#
if ( ${FPM_FC} == "ifx" ) then
    echo "Copying test.f90_intel to test.f90"
    cp test/test.f90_intel test/test.f90
else
    echo "Copying test.f90_full to test.f90"
    cp test/test.f90_full test/test.f90
endif
#
fpm test  >&  out.log
foreach file ( `ls -1 Out` )
    echo "Differences for $file"
    diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Out/$file
    echo "End Differences"
    rm $file
    echo
end
#
rm test/test.f90
#

#!/bin/csh
#
if ( ${FPM_FC} == "ifx" ) then
    echo "Copying test.f90_intel to test.f90"
    cp test/test.f90_intel test/test.f90
else
    echo "Copying test.f90_full to test.f90"
    cp test/test.f90_full test/test.f90
endif
echo
#
echo "Compiler Version:"
if ( ${FPM_FC} == "flang-new" ) then
    flang --version
else
    ${FPM_FC} --version
endif
echo
#
fpm build
#
rm test/test.f90
#

#!/bin/csh
#
fpm test  --  Data/data.dat  >&  out.log
foreach file ( `ls -1 Out` )
    echo "Differernces for $file"
    diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Out/$file
    echo "End differences"
    rm $file
    echo
end
#

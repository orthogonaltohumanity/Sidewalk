echo COMPILING FORTRAN TO SIDEWALK TRANSPILER A
gfortran sidewalk.f90 -o sidewalk -fbacktrace -fcheck=all
./sidewalk turing_proof.wlk
echo TESTING
gfortran main.f90 -o test -fbacktrace -fcheck=all
./test


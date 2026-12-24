# Description

This impliements the box-muller algorithm to draw two normal distribution values from a mean and standard deviation.  This was adopted and modified from: www.giuseppeforte.me/uploads/7/9/7/6/79768858/boxmul.pdf.

# Objects Created

Objects created: Box_Muller_Data

Public functions:
- set_Seed ( Seed )
   * Seed   - ikind: the seed value to start the random number generator
   * Result - logical: .true. if succedded, .false. if failed

Public pure functions:
- Box_Muller ( N, Mean, StdDev )
   * N      - ikind: the number of iterations to use (must be even and checked)
   * Mean   - rkind: the mean of the distribution being generated
   * StdDev - rkind: the standard deviation (square root of the variance) of the distribution being generate
   * Result - rkind,dim(:): N random numbers as specified
- Box_Muller ( Mean, StdDev, index )
   * Mean   - rkind: the mean of the distribution being generated
   * StdDev - rkind: the standard deviation (square root of the variance) of the distribution being generate
   * index  - ikind: the index used to modify the seed
   * Result - rkind,dim(2): two random numbers as specified

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use box_muller_data_mod
!
Integer(KIND=ikind)                         :: i, N, Seed
Real(KIND=rkind)                            :: mean, stddev
Real(KIND=rkind), Allocatable, Dimension(:) :: data
Real(KIND=rkind), Allocatable, Dimension(2) :: temp
Type ( Box_Muller_Data )                    :: BMD
!
Seed   = 1234567890_ikind
N      = 2000000000_ikind
mean   = 1.0_rkind
stddev = 0.5_rkind
!
If ( .not. BMD%Box_Muller_Seed ( Seed ) ) Error Stop "Box_Muller_Seed failed"
!
data = BMD%Box_Muller ( N, mean, stddev )
!
Do Concurrent ( i = 1:N:2 ) Default ( none ) &
        Local ( temp )                       &
	Shared ( mean, stddev, data )
   temp = BMD%Box_Muller ( mean, stddev, i )
   data(i)   = temp(1)
   data(i+1) = temp(2)
End Do 
```

# Called Objects

- kind_parameters_mod
- random_number_data_mod
- statistics_data_mod

# Testing

No extra testing is performed.  The data is compared to the input mean and standard deviation to a tolerance of 1.0E-4

# Left to do

1. GPU ultization
2. Coarray utilization
3. lfortran errors, gfortran can't handle do concurrent default ( none )
4. flang can't handle real128


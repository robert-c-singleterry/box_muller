# Description

This impliements the box-muller algorithm to draw two normal distribution values from a mean and standard deviation.  This was adopted and modified from: www.giuseppeforte.me/uploads/7/9/7/6/79768858/boxmul.pdf.

# Objects Created

Objects created: Box_Muller_Data

Public functions:
- Box_Muller ( N, Mean, StdDev, RND_debug=, BMD_debug= )
   * N         - ikind: the number of iterations to use (must be even and checked)
   * Mean      - rkind: the mean of the distribution being generated
   * StdDev    - rkind: the standard deviation (square root of the variance) of the distribution being generate
   * RND_debug - logical,optional: write the random number (0,1] to the screen used in the box muller algorithm
   * BMD_debug - logical,optional: write the random number about the mean and standard deviation to the screen
   * Result    - logical: .true. if successful and .flase. if not
- Box_Muller ( Mean, StdDev, RND_debug=, BMD_debug= )
   * Mean      - rkind: the mean of the distribution being generated
   * StdDev    - rkind: the standard deviation (square root of the variance) of the distribution being generate
   * RND_debug - logical,optional: write the random number (0,1] to the screen used in the box muller algorithm
   * BMD_debug - logical,optional: write the random number about the mean and standard deviation to the screen
   * Result    - rkind: the random number from the input mean and standard deviation
- get_Calculated_Mean()
   * Results - rkind: the calculated mean of the data over N
- get_Calculated_StdDev()
   * Results - rkind: the calculated standard devistion of the data over N
- Box_Muller_Reset()
   * Result - logical: .true. if successful and .flase. if not

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use box_muller_data_mod
!
Integer(KIND=ikind)      :: i, N
Real(KIND=rkind)         :: ans, mean, stddev, tol=1.0E-4_rkind
Type ( Box_Muller_Data ) :: BMD
!
N      = 100000000
mean   = 1.0_rkind
stddev = 0.5_rkind
!
iF ( .not. BMD%Box_Muller ( N, mean, stddev ) ) Error Stop "Box_Muller failed"
!
If ( .not. ( abs ( BMD%get_Calculated_Mean  () - mean   ) .gt. tol ) ) Error Stop "Calculated mean   is not within tolerance of the input mean  "
If ( .not. ( abs ( BMD%get_Calculated_StdDev() - stddev ) .gt. tol ) ) Error Stop "Calculated stddev is not within tolerance of the input stddev"
!
If ( .not. BMD%Box_Muller_Reset() ) Error Stop "Box_Muller_Reset failed"
!
Do i = 1, N
   ans = BMD%Box_Muller ( mean, stddev )
End Do 
```

# Called Objects

- kind_parameters_mod
- random_number_data_mod
- statistics_data_mod

# Testing

No extra testing is performed.

# Left to do

1. AVX
2. Do Concurrent
3. OpenMP/OpenMPI

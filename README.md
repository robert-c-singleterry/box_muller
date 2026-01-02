# Description

This impliements the box-muller algorithm to draw two normal distribution values from a mean and standard deviation.  This was adopted and modified from: www.giuseppeforte.me/uploads/7/9/7/6/79768858/boxmul.pdf.

# Objects Created

Objects created: Box_Muller_Data

Public functions:
- Box_Muller ( N, Mean, StdDev )
   * N      - ikind: the number of iterations to use (must be even and checked)
   * Mean   - rkind: the mean of the distribution being generated
   * StdDev - rkind: the standard deviation (square root of the variance) of the distribution being generate
- get_Calculated_Mean()
   * Results - rkind: the calculated mean of the data over N
- get_Calculated_StdDev()
   * Results - rkind: the calculated standard devistion of the data over N

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use box_muller_data_mod
!
Integer(KIND=ikind)      :: N
Real(KIND=rkind)         :: mean, stddev, tol=1.0E-4_rkind
Type ( Box_Muller_Data ) :: BMD
!
N = 100000000
mean   = 1.0_rkind
stddev = 0.5_rkind0
!
Call BMD%Box_Muller ( N, mean, stddev )
!
If ( abs ( BMD%get_Calculated_Mean  () - mean   ) .gt. tol ) Then
   Print *, 'An error occured'
End If
If ( abs ( BMD%get_Calculated_StdDev() - stddev ) .gt. tol ) Then
   Print *, 'An error occured'
End If
```

# Called Objects

- kind_parameters_mod
- random_number_data_mod
- statistics_data_mod

# Testing

No extra testing is performed.

# Left to do

- none
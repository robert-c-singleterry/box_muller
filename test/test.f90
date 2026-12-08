Program test
!
  Use kind_parameters_mod
  Use command_line_argument_data_mod
  Use box_muller_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)                         :: N, i, j, num, LU
!
  Real(KIND=rkind)                            :: mean, stddev, tol, amean, astddev, rdum
  Real(KIND=rkind), Allocatable, Dimension(:) :: data
!
  Character(LEN=1024)                         :: FILE, ctest, ctol, cdata, cmean, cstddev
  Character(LEN=256)                          :: string
!
  Logical                                     :: Error
!
  Type ( Command_Line_Argument_Data )         :: CLAD
  Type ( Box_Muller_Data )                    :: BMD
!
! Get input file name
!
  Error = CLAD%Command_Line_Argument ( 1, FILE )
!
! Read the number of tests
!
  Open ( newunit=LU, file=FILE, status='old' )
  Read ( unit=LU, fmt=* ) num
!
! Loop over the number of tests
!
  Do j = 1, num
!
! Read the mean and std dev and tolerance
!
     Read ( unit=LU, fmt=* ) mean, stddev, N, tol
!
! Tell the user what is going on
!
     Write ( *, '(a,i10,2(1x,1pe22.15),a,1pe22.15)' ) 'Performing the array   Box Muller algorithm: N,mean,stddev = ', N, mean, stddev, ' to a tolerance of ', tol
!
! Create the terms of the guassian distribution with mean and stddev by array
!
     If ( .not. BMD%Box_Muller ( N, mean, stddev ) ) Error Stop "Box Muller Array failed"
!
! Check the input versus calcualted values
!
     If ( absolute ( BMD%get_Calculated_Mean(),   mean,   tol ) ) Then
        Write ( ctest,  '(i0)'      ) j
        Write ( ctol,   '(1pe14.7)' ) tol
        Write ( cmean,  '(1pe14.7)' ) mean
        Write ( cdata,  '(1pe14.7)' ) BMD%get_Calculated_Mean()
        string = 'Mean check failed for array test ' // trim(ctest) // ' at a tolerance of ' // trim(ctol) // ' with values of (mean,cmean) = ' // trim(cmean) // ' ' // trim(cdata)
        Error Stop string
     End If
     If ( absolute ( BMD%get_Calculated_StdDev(), stddev, tol ) ) Then
        Write ( ctest,   '(i0)'      ) j
        Write ( ctol,    '(1pe14.7)' ) tol
        Write ( cstddev, '(1pe14.7)' ) stddev
        Write ( cdata,   '(1pe14.7)' ) BMD%get_Calculated_StdDev()
        string = 'Std Dev check failed for array test ' // trim(ctest) // ' at a tolerance of ' // trim(ctol) // ' with values of (mean,cmean) = ' // trim(cstddev) // ' ' // trim(cdata)
        Error Stop string
     End If
!
! Reset BMD
!
     If ( .not. BMD%Box_Muller_Reset() ) Error Stop "Box Muller Reset Failed"
!
! Tell the user what is going on
!
     Write ( *, '(a,i10,2(1x,1pe22.15),a,1pe22.15)' ) 'Performing the element Box Muller algorithm: N,mean,stddev = ', N, mean, stddev, ' to a tolerance of ', tol
!
! Create the terms of the guassian distribution with mean and stddev by element
!
     Allocate ( data(N) )
     Do i = 1, N
        data(i) = BMD%Box_Muller ( mean, stddev )
     End Do
     amean   = sum(data) / N
!
     Do i = 1, N
        data(i) = ( data(i) - amean ) * ( data(i) - amean )
     End Do
     astddev = sqrt ( sum(data) / N )
!
! Check the input versus calcualted values
!
     If ( absolute ( amean,   mean,   tol ) ) Then
        Write ( ctest,  '(i0)'      ) j
        Write ( ctol,   '(1pe14.7)' ) tol
        Write ( cmean,  '(1pe14.7)' ) mean
        Write ( cdata,  '(1pe14.7)' ) amean
        string = 'Mean check failed for element test ' // trim(ctest) // ' at a tolerance of ' // trim(ctol) // ' with values of (mean,cmean) = ' // trim(cmean) // ' ' // trim(cdata)
        Error Stop string
     End If
     If ( absolute ( astddev, stddev, tol ) ) Then
        Write ( ctest,   '(i0)'      ) j
        Write ( ctol,    '(1pe14.7)' ) tol
        Write ( cstddev, '(1pe14.7)' ) stddev
        Write ( cdata,   '(1pe14.7)' ) astddev
        string = 'Std Dev check failed for element test ' // trim(ctest) // ' at a tolerance of ' // trim(ctol) // ' with values of (mean,cmean) = ' // trim(cstddev) // ' ' // trim(cdata)
        Error Stop string
     End If
!
     Deallocate ( data )
!
! Reset BMD
!
     If ( .not. BMD%Box_Muller_Reset() ) Error Stop "Box Muller Reset Failed"
!
! End of loop over the number of tests
!
  End Do
!
! Close the input file
!
  Close ( unit=LU )
!
! Test Passed
!
  Print *, 'Test passed.'
!
Contains
!
  elemental function absolute ( val, expect, tol ) result ( failed )
    implicit none
    real(KIND=rkind), Intent(in) :: val, expect, tol
    logical                      :: failed
    real(KIND=rkind)             :: re
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/abs(expect)
    else
       re = abs(val-expect)
    end if
    if ( re .le. tol ) then
       failed = .false.
    else
       failed = .true.
    end If
 end function absolute
!
End Program test

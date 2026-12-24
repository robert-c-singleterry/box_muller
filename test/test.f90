Program test
!
  Use kind_parameters_mod
  Use command_line_argument_data_mod
  Use statistical_data_mod
!
  Use box_muller_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)                         :: N, i, j, num, LU, seed
!
  Real(KIND=rkind)                            :: mean, stddev, tol, amean, astddev, emean, estddev, eatol=1.0e-15_rkind
  Real(KIND=rkind), Allocatable, Dimension(:) :: adata, edata
  Real(KIND=rkind),              Dimension(2) :: temp
!
  Character(LEN=1024)                         :: FILE
!
  Type ( Command_Line_Argument_Data )         :: CLAD
  Type ( Statistical_Data )                   :: SD
  Type ( Box_Muller_Data )                    :: BMD
!
!****************************************************************************************************
! Get input file name
!****************************************************************************************************
!
  If ( CLAD%Command_Line_Argument ( 1, FILE ) ) Error Stop "Command_Line_Argument failed"
  If ( CLAD%get_LEN() .eq. 0 ) Then
     Error Stop "$ fpm test -- <filename for data>"
  End If
!
!****************************************************************************************************
! Open the file and read the number of tests
!****************************************************************************************************
!
  Open ( newunit=LU, file=FILE, status='old' )
  Read ( unit=LU, fmt=* ) num
!
!****************************************************************************************************
! Loop over the number of tests
!****************************************************************************************************
!
  Do j = 1, num
!
!****************************************************************************************************
! Read the mean and std dev and tolerance
!****************************************************************************************************
!
     Read ( unit=LU, fmt=* ) mean, stddev, N, seed, tol
!
!****************************************************************************************************
! Check that N is less then HUGE(1_ikind)
!****************************************************************************************************
!
     If ( N .gt. Huge(1_ikind) ) Error Stop "N is larger than the maximum ikind value"
!
!****************************************************************************************************
! Check that N is even
!****************************************************************************************************
!
     If ( mod ( N, 2_ikind ) .ne. 0_ikind ) Error Stop "N is not even"
!
!****************************************************************************************************
! Tell the user what is going on
!****************************************************************************************************
!
     Write ( *, '(a,i10,2(1x,1pe22.15),1x,i15,a,1pe22.15)' ) 'Performing the array   Box Muller algorithm: N,mean,stddev,seed = ', N, mean, stddev, seed, ' to a tolerance of ', tol
!
!****************************************************************************************************
! Set the Box Muller seed
!****************************************************************************************************
!
     If ( .not. BMD%Box_Muller_seed ( seed ) ) Error Stop "setting seed failed"
!
!****************************************************************************************************
! Create the terms of the guassian distribution with mean and stddev by array
!****************************************************************************************************
!
     adata = BMD%Box_Muller ( N, mean, stddev )
!
!****************************************************************************************************
! Get the statistical mean and std_Dev
!****************************************************************************************************
!
     If ( .not. SD%set_Data ( adata )       ) Error Stop "set_Data failed"
     amean   = SD%get_Mean   ()
     astddev = SD%get_Std_Dev()
     If ( absolute ( amean,   mean,   tol ) ) Error Stop "Mean test failed"
     If ( absolute ( astddev, stddev, tol ) ) Error Stop "Standard Deviation test failed"
     If ( .not. SD%clear_Data()             ) Error Stop "clear_Data failed"
!
!****************************************************************************************************
! Tell the user what is going on
!****************************************************************************************************
!
     Write ( *, '(a,i10,2(1x,1pe22.15),1x,i15,a,1pe22.15)' ) 'Performing the element Box Muller algorithm: N,mean,stddev,seed = ', N, mean, stddev, seed, ' to a tolerance of ', tol
!
!****************************************************************************************************
! Set the Box Muller seed
!****************************************************************************************************
!
     If ( .not. BMD%Box_Muller_seed ( seed ) ) Error Stop "setting seed failed"
!
!****************************************************************************************************
! Create the terms of the guassian distribution with mean and stddev by element
!****************************************************************************************************
!
     Allocate ( edata(N) )
     Do Concurrent ( i = 1:N:2 ) Default ( none ) &
          Local ( temp )                          &
          Shared ( mean, stddev, edata )
        temp = BMD%Box_Muller ( mean, stddev, i )
        edata(i)   = temp(1)
        edata(i+1) = temp(2)
     End Do
!
!****************************************************************************************************
! Get the statistical mean and std_Dev
!****************************************************************************************************
!
     If ( .not. SD%set_Data ( edata )       ) Error Stop "set_Data failed"
     emean   = SD%get_Mean   ()
     estddev = SD%get_Std_Dev()
     If ( absolute ( emean,   mean,   tol ) ) Error Stop "Mean test failed"
     If ( absolute ( estddev, stddev, tol ) ) Error Stop "Standard Deviation test failed"
     If ( .not. SD%clear_Data()             ) Error Stop "clear_Data failed"
!
!****************************************************************************************************
! Deallocate memory
!****************************************************************************************************
!
     Deallocate ( adata, edata )
!
!****************************************************************************************************
! Check the edata and adata mean and standard deviation
!****************************************************************************************************
!
     If ( absolute ( amean,   emean,   eatol ) ) Error Stop "Array and Element means are not the same"
     If ( absolute ( astddev, estddev, eatol ) ) Error Stop "Array and Element std devs are not the same"
!
!****************************************************************************************************
! End of loop over the number of tests
!****************************************************************************************************
!
  End Do
!
!****************************************************************************************************
! Close the input file
!****************************************************************************************************
!
  Close ( unit=LU )
!
!****************************************************************************************************
! Test Passed
!****************************************************************************************************
!
  Print *, 'Test passed.'
!
!====================================================================================================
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

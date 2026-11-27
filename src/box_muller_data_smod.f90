Submodule ( box_muller_data_mod ) box_muller_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm by element
!****************************************************************************************************
!
  Module Procedure Box_Muller_element
!
     Real(KIND=srkind), Parameter :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
     Real(KIND=srkind), Save      :: u1, u2
     Real(KIND=srkind)            :: m, s, a
     Logical,           Save      :: odd=.true.
!
     If ( BMD%RND%get_RN_Init() ) Then
!
        m = Real ( Mean,   srkind )
        s = Real ( StdDev, srkind )
!
        If ( odd ) Then
           u1 = BMD%RND%RNQ()
           u2 = BMD%RND%RNQ()
           a = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
           odd = .false.
        Else
           a = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
           odd = .true.
        End If
!
        ans = Real ( a, rkind )
!
     Else
!
        Error Stop "Box_Muller_element: Random Number Generator has not been initialized"
!
     End If
!
  End Procedure Box_Muller_element
!
!****************************************************************************************************
! Perform the Box-Muller algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_array
!
     Use statistical_data_mod
!
     Integer(KIND=ikind)                          :: iter
     Integer(KIND=sikind)                         :: Seed = 987654321098_sikind
     Real(KIND=srkind),              Dimension(2) :: temp
     Real(KIND=srkind), Allocatable, Dimension(:) :: Data
     Character(LEN=1024)                          :: cN, string
     Type ( Statistical_Data )                    :: SD
!
     If ( mod(N,2_ikind) .ne. 0_ikind ) Then
        Write ( cN, * ) N
        string = 'set_Box_Muller_Parameters: N is not even and it must be: ' // trim(cN)
        Error Stop string
     End If
!
     Allocate ( Data(N) )
!
     temp(1) = BMD%RND%RNQ ( Seed )
!
     BMD%Mean   = Mean
     BMD%StdDev = StdDev
!
     If ( BMD%RND%get_RN_Init() ) Then
        Do iter = 1, N, 2
           temp = BMD%Box_Muller_iteration ( )
           Data(iter  ) = temp(1)
           Data(iter+1) = temp(2)
        End Do
     Else
        Error Stop "Box_Muller_element: Random Number Generator has not been initialized"
     End If
!
     Call SD%set_data ( Real ( Data, rkind ) )
     BMD%Cal_Mean   = SD%get_mean()
     BMD%Cal_StdDev = SD%get_std_dev()
     Call SD%clear_data()
!
     Deallocate ( Data )
!
     Success = .true.
!
  End Procedure Box_Muller_array
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_iteration
!
    Real(KIND=srkind), Parameter    :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
    Real(KIND=srkind)               :: u1, u2, m, s
!
    m = Real ( BMD%Mean,   srkind )
    s = Real ( BMD%StdDev, srkind )
!
    u1 = BMD%RND%RNQ()
    u2 = BMD%RND%RNQ()
    ans(1) = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
    ans(2) = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
!
  End Procedure Box_Muller_iteration
!
!****************************************************************************************************
! Get calculated mean and stddev
!****************************************************************************************************
!
  Module Procedure get_Calculated_Mean
     ans = BMD%Cal_Mean
  End Procedure get_Calculated_Mean
!
  Module Procedure get_Calculated_StdDev
     ans = BMD%Cal_StdDev
  End Procedure get_Calculated_StdDev
!
End Submodule box_muller_data_smod

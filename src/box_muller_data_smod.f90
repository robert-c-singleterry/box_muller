Submodule ( box_muller_data_mod ) box_muller_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Perform the Box-Muller algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_array
!
     Use statistical_data_mod
!
     Integer(KIND=ikind)                         :: iter
     Real(KIND=rkind),              Dimension(2) :: temp
     Real(KIND=rkind), Allocatable, Dimension(:) :: Data
     Character(LEN=1024)                         :: cN, string
     Type ( Statistical_Data )                   :: SD
!
     If ( mod(N,2_ikind) .ne. 0_ikind ) Then
        Write ( cN, * ) N
        string = 'set_Box_Muller_Parameters: N is not even and it must be: ' // trim(cN)
        Error Stop string
     End If
!
     Allocate ( Data(N) )
!
     BMD%Mean   = Mean
     BMD%StdDev = StdDev
!
     Do iter = 1, N, 2
        temp = BMD%Box_Muller_iteration ( )
        Data(iter  ) = temp(1)
        Data(iter+1) = temp(2)
     End Do
!
     Call SD%set_data ( Data )
     BMD%Cal_Mean   = SD%get_mean()
     BMD%Cal_StdDev = SD%get_std_dev()
     Call SD%clear_data()
!
     Deallocate ( Data )
!
     ans = 0.0_rkind
!
  End Procedure Box_Muller_array
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm by element
!****************************************************************************************************
!
  Module Procedure Box_Muller_element
!
    Real(KIND=rkind), Parameter :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
    Real(KIND=rkind), Save      :: u1, u2
    Logical,          Save      :: odd=.true.
!
    If ( odd ) Then
       u1 = RND%RN()
       u2 = RND%RN()
       ans = Mean + ( StdDev * Sqrt ( -2.0_rkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
       odd = .false.
    Else
       ans = Mean + ( StdDev * Sqrt ( -2.0_rkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
       odd = .true.
    End If
!
  End Procedure Box_Muller_element
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_iteration
!
    Real(KIND=rkind), Parameter :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
    Real(KIND=rkind)            :: u1, u2
!
    u1 = BMD%RND%RN()
    u2 = BMD%RND%RN()
    ans(1) = BMD%Mean + ( BMD%StdDev * Sqrt ( -2.0_rkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
    ans(2) = BMD%Mean + ( BMD%StdDev * Sqrt ( -2.0_rkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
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

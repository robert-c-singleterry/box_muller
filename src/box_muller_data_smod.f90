Submodule ( box_muller_data_mod ) box_muller_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Actually implement two iterations of the algorithmReset the Box-Muller random number seed
!****************************************************************************************************
!
  Module Procedure Box_Muller_Seed
     Success = .false.
     If ( .not. BMD%RND%set_Seed ( Int ( Seed, sikind ) ) ) Then
        Write ( *, '(a)' ) 'Box_Muller_Seed: RND%RN_Seed failed'
        Return
     End If
     Success        = .true.
  End Procedure Box_Muller_Seed
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm by element
!****************************************************************************************************
!
  Module Procedure Box_Muller_element
!
     Real(KIND=srkind), Parameter :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
!
     Real(KIND=srkind)            :: u1, u2
     Real(KIND=srkind)            :: m, s, a1, a2
!
     m = Real ( Mean,   srkind )
     s = Real ( StdDev, srkind )
!
     u1 = BMD%RND%PRNQ ( Int ( index,           sikind ) )
     u2 = BMD%RND%PRNQ ( Int ( index + 1_ikind, sikind ) )
     a1 = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
     a2 = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
!
     ans(1) = Real ( a1, rkind )
     ans(2) = Real ( a2, rkind )
!
  End Procedure Box_Muller_element
!
!****************************************************************************************************
! Perform the Box-Muller algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_array
!
     Integer(KIND=sikind)                          :: iter
!
     Real(KIND=srkind),              Dimension(2) :: temp
     Real(KIND=srkind), Allocatable, Dimension(:) :: Data
!
     If ( mod(N,2_ikind) .ne. 0_ikind ) Then
        Error Stop "Box_Muller_array: N is not even"
     End If
!
     Allocate ( Data(N) )
!
     Do Concurrent ( iter = 1:N-1:2 ) Default ( none ) &
          Local  ( temp )                              &
          Shared ( Data, Mean, StdDev )
!
        temp = BMD%Box_Muller_element ( Mean, StdDev, iter )
        Data(iter  ) = temp(1)
        Data(iter+1) = temp(2)
!
     End Do
!
     Allocate ( ans(N) )
     ans = Real ( Data, rkind )
     Deallocate ( Data )
!
  End Procedure Box_Muller_array
!
End Submodule box_muller_data_smod

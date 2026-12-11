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
!
     Integer(KIND=sikind)         :: Seed = 987654321098_sikind
!
     Real(KIND=srkind), Save      :: u1, u2
     Real(KIND=srkind)            :: m, s, a
!
     Logical                      :: RND_yes, BMD_yes
     Logical,           Save      :: odd=.true.
!
     If ( Present(RND_debug) ) Then
        RND_yes = RND_debug
     Else
        RND_yes = .false.
     End If
!
     If ( Present(BMD_debug) ) Then
        BMD_yes = BMD_debug
     Else
        BMD_yes = .false.
     End If
!
     m = Real ( Mean,   srkind )
     s = Real ( StdDev, srkind )
!
     If ( odd ) Then
        If ( BMD%RND%get_RN_Init() ) Then
           u1 = BMD%RND%RNQ(debug=RND_yes)
           u2 = BMD%RND%RNQ(debug=RND_yes)
        Else
           u1 = BMD%RND%RNQ(seed=Seed,debug=RND_yes)
           u2 = BMD%RND%RNQ(debug=RND_yes)
        End If
        a = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
        odd = .false.
     Else
        a = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
        odd = .true.
     End If
!
     ans = Real ( a, rkind )
     If ( BMD_yes ) Write ( *, '(a,1pe14.7,a,1pe14.7,a,1pe26.16)' ) 'Box_Muller_element: random number about mean (', Mean, ') and StdDev (', StdDev, ') and 16 digit random number = ', ans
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
!
     Real(KIND=srkind),              Dimension(2) :: temp
     Real(KIND=srkind), Allocatable, Dimension(:) :: Data
!
     Character(LEN=1024)                          :: cN, string
!
     Logical                                      :: RND_yes, BMD_yes
!
     Type ( Statistical_Data )                    :: SD
!
     Success = .false.
!
     If ( Present(RND_debug) ) Then
        RND_yes = RND_debug
     Else
        RND_yes = .false.
     End If
!
     If ( Present(BMD_debug) ) Then
        BMD_yes = BMD_debug
     Else
        BMD_yes = .false.
     End If
!
     If ( mod(N,2_ikind) .ne. 0_ikind ) Then
        Write ( cN, * ) N
        Write ( *, '(a)' ) 'Box_Muller_array: N is not even and it must be: ' // trim(cN)
        Return
     End If
!
     Allocate ( Data(N) )
!
     BMD%Mean   = Mean
     BMD%StdDev = StdDev
!
     Do iter = 1, N-1, 2
        temp = BMD%Box_Muller_iteration ( RND_yes, BMD_yes )
        Data(iter  ) = temp(1)
        Data(iter+1) = temp(2)
     End Do
!
     If ( .not. SD%set_data ( Real ( Data, rkind ) ) ) Error Stop "Box_Muller_array: SD%set_data failed"
     BMD%Cal_Mean   = SD%get_mean()
     BMD%Cal_StdDev = SD%get_std_dev()
     If ( .not. SD%clear_data() ) Error Stop "Box_Muller_array: SD%clear_data failed"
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
  Module Procedure Box_Muller_Reset
     Success = .false.
     If ( BMD%RND%RN_Reset() ) Then
        BMD%N          = 0_ikind
        BMD%Mean       = 0.0_rkind
        BMD%StdDev     = 0.0_rkind
        BMD%Cal_Mean   = HUGE(1.0_rkind)
        BMD%Cal_StdDev = HUGE(1.0_rkind)
     Else
        Write ( *, '(a)' ) 'Box_Muller_Reset: RND%RN_Reset failed'
        Return
     End If
     Success        = .true.
  End Procedure Box_Muller_Reset
!
!****************************************************************************************************
! Actually implement two iterations of the algorithm
!****************************************************************************************************
!
  Module Procedure Box_Muller_iteration
!
     Integer(KIND=sikind)            :: Seed = 987654321098_sikind
     Real(KIND=srkind), Parameter    :: TwoPi = 2.0_srkind * ( 4.0_srkind * atan(1.0_srkind) )
     Real(KIND=srkind)               :: u1, u2, m, s
!
     m = Real ( BMD%Mean,   srkind )
     s = Real ( BMD%StdDev, srkind )
!
     If ( BMD%RND%get_RN_Init() ) Then
        u1 = BMD%RND%RNQ(debug=RND_debug)
     Else
        u1 = BMD%RND%RNQ(seed=Seed,debug=RND_debug)
     End If
     u2 = BMD%RND%RNQ(debug=RND_debug)
     ans(1) = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Cos ( TwoPi * u2 ) )
     ans(2) = m + ( s * Sqrt ( -2.0_srkind * Log(u1) ) * Sin ( TwoPi * u2 ) )
     If ( BMD_debug ) Then
        Write ( *, '(a,1pe14.7,a,1pe14.7,a,1pe26.16)' ) 'Box_Muller_iteration: random number 1 about mean (', m, ') and StdDev (', s, ') and 16 digit random number = ', ans(1)
        Write ( *, '(a,1pe14.7,a,1pe14.7,a,1pe26.16)' ) 'Box_Muller_iteration: random number 2 about mean (', m, ') and StdDev (', s, ') and 16 digit random number = ', ans(2)
     End If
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

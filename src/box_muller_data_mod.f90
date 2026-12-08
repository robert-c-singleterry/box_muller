Module box_muller_data_mod
!
  Use kind_parameters_mod
  Use random_number_data_mod
!
  Implicit None
!
!****************************************************************************************************
! Contains the Box Muller algorithm to draw a normal distribution from a mean and standard devistion
! Algorithm adapted from: www.giuseppeforte.me/uploads/7/9/7/6/79768858/boxmul.pdf
!****************************************************************************************************
!
  Private
  Public :: Box_Muller_Data
!
  Type Box_Muller_Data
!
     Private
!
     Integer(KIND=ikind)         :: N
     Real(KIND=rkind)            :: Mean, StdDev
     Real(KIND=rkind)            :: Cal_Mean=HUGE(1.0_rkind), Cal_StdDev=HUGE(1.0_rkind)
     Type ( Random_Number_Data ) :: RND
!
  Contains
!
    Procedure, Private ::               Box_Muller_element, Box_Muller_array
    Generic,   Public  :: Box_Muller => Box_Muller_element, Box_Muller_array
    Procedure, Public  :: Box_Muller_Reset
!
    Procedure, Private :: Box_Muller_iteration
!
    Procedure, Public  :: get_Calculated_Mean
    Procedure, Public  :: get_Calculated_StdDev
!
  End Type Box_Muller_Data
!
  Interface
!
     Module Function Box_Muller_element ( BMD, Mean, StdDev, RND_debug, BMD_debug ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Real(KIND=rkind),          Intent(in)    :: Mean, StdDev
       Logical, Optional,         Intent(in)    :: RND_debug, BMD_debug
       Real(KIND=rkind)                         :: ans
     End Function Box_Muller_element
!
     Module Function Box_Muller_array ( BMD, N, Mean, StdDev, RND_debug, BMD_debug ) Result ( Success )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Integer(KIND=ikind),       Intent(in)    :: N
       Real(KIND=rkind),          Intent(in)    :: Mean, StdDev
       Logical, Optional,         Intent(in)    :: RND_debug, BMD_debug
       Logical                                  :: Success
     End Function Box_Muller_array
!
     Module Function Box_Muller_Reset ( BMD ) Result ( Success )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Logical                                  :: Success
     End Function Box_Muller_Reset
!
     Module Function Box_Muller_iteration ( BMD, RND_debug, BMD_debug ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Logical,                   Intent(in)    :: RND_debug, BMD_debug
       Real(KIND=srkind), Dimension(2)          :: ans
     End Function Box_Muller_iteration
!
     Module Function get_Calculated_Mean ( BMD ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Real(KIND=rkind)                         :: ans
     End Function get_Calculated_Mean
!
     Module Function get_Calculated_StdDev ( BMD ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Real(KIND=rkind)                         :: ans
     End Function get_Calculated_StdDev
!
  End Interface
!
End Module box_muller_data_mod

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
     Type ( Random_Number_Data ) :: RND
!
  Contains
!
    Procedure, Public  :: Box_Muller_Seed
!
    Procedure, Private ::               Box_Muller_element, Box_Muller_array
    Generic,   Public  :: Box_Muller => Box_Muller_element, Box_Muller_array
!
  End Type Box_Muller_Data
!
  Interface
!
     Module Function Box_Muller_Seed ( BMD, Seed ) Result ( Success )
       Implicit none
       Class ( Box_Muller_Data ), Intent(inout) :: BMD
       Integer(KIND=ikind),       Intent(in)    :: Seed
       Logical                                  :: Success
     End Function Box_Muller_Seed
!
     Module Pure Function Box_Muller_element ( BMD, Mean, StdDev, index ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ), Intent(in) :: BMD
       Real(KIND=rkind),          Intent(in) :: Mean, StdDev
       Integer(KIND=ikind),       Intent(in) :: index
       Real(KIND=rkind), Dimension(2)        :: ans
     End Function Box_Muller_element
!
     Module Pure Function Box_Muller_array ( BMD, N, Mean, StdDev ) Result ( ans )
       Implicit none
       Class ( Box_Muller_Data ),       Intent(in) :: BMD
       Integer(KIND=ikind),             Intent(in) :: N
       Real(KIND=rkind),                Intent(in) :: Mean, StdDev
       Real(KIND=rkind), Allocatable, Dimension(:) :: ans
     End Function Box_Muller_array
!
  End Interface
!
End Module box_muller_data_mod

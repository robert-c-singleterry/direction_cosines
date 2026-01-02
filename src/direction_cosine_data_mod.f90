Module direction_cosine_data_mod
!
  Use kind_parameters_mod
  Use point_data_mod
!
  Implicit None
!
  Private
  Public :: Direction_Cosine_Data
!
  Type Direction_Cosine_Data
     Private
     Integer(KIND=ikind)                              :: Dimen=3, l=1, m=2, n=3
     Integer(KIND=ikind)                              :: number_rays
     Character(LEN=1024), Allocatable, Dimension(:,:) :: CD
     Type ( Point_Data ), Allocatable, Dimension(:)   :: DC
  Contains
!
     Procedure, Public  :: set_Number_Rays
     Procedure, Private ::                   set_DC_Ray
     Generic,   Public  :: set_DirCosine  => set_DC_Ray
     Procedure, Private ::                   get_DC_All, get_DC_Ray, get_DC_Element
     Generic,   Public  :: get_DirCosine  => get_DC_All, get_DC_Ray, get_DC_Element
     Procedure, Private ::                   get_CD_ray, get_CD_Element   ! get_CD_Ray throws a compiler error under GCC 12.1
     Generic,   Public  :: get_CDirCosine => get_CD_ray, get_CD_Element
!
     Procedure, Private :: Convert_c2r
     Procedure, Private :: Length
     Procedure, Private :: Renormalize
!
     Procedure, Public  :: get_Dimen
     Procedure, Public  :: get_lindex
     Procedure, Public  :: get_mindex
     Procedure, Public  :: get_nindex
     Procedure, Public  :: get_Number_Rays
     Procedure, Public  :: Check_DirCosine
     Procedure, Public  :: Read_Direction_Cosines
     Procedure, Public  :: Write_Direction_Cosines
!
  End Type Direction_Cosine_Data
!
  Interface
!
     Module Function get_Dimen ( DCD ) Result ( Dimen )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind)                            :: Dimen
     End Function get_Dimen
!
     Module Function get_lindex ( DCD ) Result ( lindex )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind)                            :: lindex
     End Function get_lindex
!
     Module Function get_mindex ( DCD ) Result ( mindex )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind)                            :: mindex
     End Function get_mindex
!
     Module Function get_nindex ( DCD ) Result ( nindex )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind)                            :: nindex
     End Function get_nindex
!
     Module Function get_Number_Rays ( DCD ) Result ( rays )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind)                            :: rays
     End Function get_Number_Rays
!
     Module Function get_DC_All ( DCD ) Result ( array )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Type ( Point_Data ), Allocatable, Dimension(:) :: array
     End Function get_DC_All
!
     Module Function get_DC_Ray ( DCD, ray ) Result ( array )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray
       Real(KIND=rkind), Dimension(3)                 :: array
     End Function get_DC_Ray
!
     Module Function get_CD_Ray ( DCD, ray ) Result ( array )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray
       Character(LEN=1024), Allocatable, Dimension(:) :: array
     End Function get_CD_Ray
!
     Module Function get_DC_Element ( DCD, ray, ind ) Result ( element )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray, ind
       Real(KIND=rkind)                               :: element
     End Function get_DC_Element
!
     Module Function get_CD_Element ( DCD, ray, ind ) Result ( element )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray, ind
       Character(LEN=1024), Allocatable               :: element
     End Function get_CD_Element
!
     Module Subroutine set_Number_Rays ( DCD, rays )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: rays
     End Subroutine set_Number_Rays
!
     Module Subroutine set_DC_Ray ( DCD, ray, array )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray
       Real(KIND=rkind), Dimension(3),  Intent(in)    :: array
     End Subroutine set_DC_Ray
!
     Module Function Check_DirCosine ( DCD, ray ) Result ( Check )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray
       Logical                                        :: Check
     End Function Check_DirCosine
!
     Module Function Length ( DCD, a, b, c ) Result ( d )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Real(KIND=rkind),                Intent(in)    :: a, b, c
       Real(KIND=rkind)                               :: d
     End Function Length
!
     Module Subroutine Renormalize ( DCD, ray )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Integer(KIND=ikind),             Intent(in)    :: ray
     End Subroutine Renormalize
!
     Module Function Convert_c2r ( DCD, strings ) Result ( reals )
       Implicit None
       Class ( Direction_Cosine_Data ),             Intent(inout) :: DCD
       Character(LEN=*), Allocatable, Dimension(:), Intent(in)    :: strings
       Real(KIND=rkind), Allocatable, Dimension(:)                :: reals
     End Function Convert_c2r
!
     Module Function Read_Direction_Cosines ( DCD, FILE ) Result ( number_rays )
       Implicit None
       Class ( Direction_Cosine_Data ), Intent(inout) :: DCD
       Character(LEN=*),                Intent(in)    :: FILE
       Integer(KIND=ikind)                            :: number_rays
     End Function Read_Direction_Cosines
!
     Module Subroutine Write_Direction_Cosines ( DCD, FILE, array )
       Implicit None
       Class ( Direction_Cosine_Data ),             Intent(inout) :: DCD
       Character(LEN=*),                            Intent(in)    :: FILE
       Type ( Point_Data ), Optional, Dimension(:), Intent(inout) :: array
     End Subroutine Write_Direction_Cosines
!
  End Interface
!
End Module direction_cosine_data_mod

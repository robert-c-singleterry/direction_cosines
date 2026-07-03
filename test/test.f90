Program test
!
! reads in DC as strings for XML output and then converts those strings to double precision through re-normalization
!
  Use kind_parameters_mod
  Use direction_cosine_data_mod
  Use point_data_mod
!
  Integer(KIND=ikind), Parameter                   :: rays=10, dimen=3, l=1, m=2, n=3
  Integer(KIND=ikind)                              :: i, j
  Real(KIND=rkind)                                 :: sr2o2 = sqrt ( 2.0_rkind ) / 2.0_rkind
  Real(KIND=rkind),    Allocatable, Dimension(:,:) :: dc
  Character(LEN=1024)                              :: FILE
  Type ( Point_Data ), Allocatable, Dimension(:)   :: dc_w, dc_t
  Type ( Direction_Cosine_Data )                   :: dc_r
!
! Check constants
!
  If ( dc_r%get_Dimen    () .ne. dimen     ) Error Stop "get_Dimen failed"
  If ( dc_r%get_lindex   () .ne. l         ) Error Stop "get_lindex failed"
  If ( dc_r%get_mindex   () .ne. m         ) Error Stop "get_mindex failed"
  If ( dc_r%get_nindex   () .ne. n         ) Error Stop "get_nindex failed"
!
! Check set_Number_Rays
!
  Call dc_r%set_Number_Rays(rays)
  If ( dc_r%get_Number_Rays() .ne. rays ) Error Stop "set_Number_Rays failed"
!
! Set dc
!
  dc = reshape ( [ +1.0_rkind, +0.0_rkind, +0.0_rkind, &
                   -1.0_rkind, +0.0_rkind, +0.0_rkind, &
                   +0.0_rkind, +1.0_rkind, +0.0_rkind, &
                   +0.0_rkind, -1.0_rkind, +0.0_rkind, &
                   +0.0_rkind, +0.0_rkind, +1.0_rkind, &
                   +0.0_rkind, +0.0_rkind, -1.0_rkind, &
                   +sr2o2,     +0.0_rkind, +sr2o2    , &
                   -sr2o2,     +0.0_rkind, +sr2o2    , &
                   +sr2o2,     +0.0_rkind, -sr2o2    , &
                   -sr2o2,     +0.0_rkind, -sr2o2      &
                 ], &
                 [dimen,rays] &
               )
!
! Set dc_w as a set of points (Point_Data) from dc
!
  Allocate ( dc_w(rays) )
  Do i = 1, rays
     If ( .not. dc_w(i)%set_Point ( dc(:,i) ) ) Error Stop "Test: set_Point for dc failed"
  End Do
!
! Write dc_w as points to a file
!
  FILE = 'gd_rays.dat'
  Call dc_r%Write_Direction_Cosines ( FILE, dc_w )
!
! Read dc_r (Direction_Cosine_Data) from the file just written
!
  If ( dc_r%Read_Direction_Cosines  ( FILE ) .ne. rays                   ) Error Stop "Read_Direction_Cosines external failed"
!
! Check the values of the read
!
  If ( dc_r%get_Number_Rays()                .ne. rays                   ) Error Stop "get_Number_Rays external failed"
  dc_t = dc_r%get_DirCosine()
  Do i = 1, dc_r%get_Number_Rays()
     If ( .not. All ( dc_r%get_DirCosine(i)  .eq. dc_w(i)%get_Point_real()  ) ) Error Stop "get_DC_Rays external failed"
     Do j = 1, dc_r%get_Dimen()
        If ( dc_t(i)%get_Point_real(j)       .ne. dc_w(i)%get_Point_real(j)   ) Error Stop "get_DC_All external failed"
        If ( dc_r%get_DirCosine(i,j)         .ne. dc_w(i)%get_Point_real(j)   ) Error Stop "get_DC_Element external failed"
     End Do
  End Do
  If ( trim(dc_r%get_CDirCosine(7,1))        .ne. '0.7071068'            ) Error Stop 'get_CD_Element external failed'
!
! Write internal data dc_r
!
  FILE = 'gd_rays.txt'
  Call dc_r%Write_Direction_Cosines ( FILE )
!
! Read and check the write values in dc_r
!
  If ( dc_r%Read_Direction_Cosines  ( FILE ) .ne. rays                   ) Error Stop "Read_Direction_Cosines internal failed"
  If ( dc_r%get_Number_Rays()                .ne. rays                   ) Error Stop "get_Number_Rays internal failed"
  dc_t = dc_r%get_DirCosine()
  Do i = 1, dc_r%get_Number_Rays()
     If ( .not. All ( dc_r%get_DirCosine(i)  .eq. dc_w(i)%get_Point_real()  ) ) Error Stop "get_DC_Rays internal failed"
     Do j = 1, dc_r%get_Dimen()
        If ( dc_t(i)%get_Point_real(j)       .ne. dc_w(i)%get_Point_real(j)   ) Error Stop "get_DC_All internal failed"
        If ( dc_r%get_DirCosine(i,j)         .ne. dc_w(i)%get_Point_real(j)   ) Error Stop "get_DC_Element internal failed"
     End Do
  End Do
!
! Test Passed
!
  Print *, " Test passed."
!
End Program test

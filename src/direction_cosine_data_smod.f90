Submodule ( direction_cosine_data_mod ) direction_cosine_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Dimen
     Dimen = DCD%Dimen
  End Procedure get_Dimen
!
  Module Procedure get_lindex
     lindex = DCD%l
  End Procedure get_lindex
!
  Module Procedure get_mindex
     mindex = DCD%m
  End Procedure get_mindex
!
  Module Procedure get_nindex
     nindex = DCD%n
  End Procedure get_nindex
!
  Module Procedure get_Number_Rays
     rays = DCD%number_rays
  End Procedure get_Number_Rays
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_DC_All
     If ( Allocated ( array ) ) Deallocate ( array )
     Allocate ( array(DCD%number_rays) )
     array = DCD%DC
  End Procedure get_DC_All
!
  Module Procedure get_DC_Ray
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        array = DCD%DC(ray)%get_Point_real()
     Else
        Write (*,'(3(a,i7))') 'get_DC_Ray passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
        array = HUGE(array(1))
     End If
  End Procedure get_DC_Ray
!
  Module Procedure get_DC_Element
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        If ( ind .ge. DCD%l  .and.  ind .le. DCD%n ) Then
           element = DCD%DC(ray)%get_Point_real(ind)
        Else
           Write (*,'(3(a,i7))') 'get_DC_Element passed index ', ind, ' was not between ', DCD%l, ' and ', DCD%n
           element = HUGE(element)
        End If
     Else
        Write (*,'(3(a,i7))') 'get_DC_Element passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
        element = HUGE(element)
     End If
  End Procedure get_DC_Element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_CD_Element
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        If ( ind .ge. DCD%l  .and.  ind .le. DCD%n ) Then
           element = DCD%CD(ind,ray)
        Else
           Write (*,'(3(a,i7))') 'get_CD_Element passed index ', ind, ' was not between ', DCD%l, ' and ', DCD%n
           element = 'index invalid'
        End If
     Else
        Write (*,'(3(a,i7))') 'get_DC_Element passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
           element = 'ray invalid'
     End If
  End Procedure get_CD_Element
!
  Module Procedure get_CD_Ray     
     If ( Allocated ( array ) ) Deallocate ( array )
     Allocate ( array(DCD%Dimen) )
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        array = DCD%CD(:,ray)
     Else
        Write (*,'(3(a,i7))') 'get_DC_Ray passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
           array = 'ray invalid'
     End If
  End Procedure get_CD_Ray
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Number_Rays
!
     DCD%number_rays = rays
!
     If ( Allocated ( DCD%DC ) ) Deallocate ( DCD%DC )
     Allocate ( DCD%DC(DCD%number_rays) )
!
     If ( Allocated ( DCD%CD ) ) Deallocate ( DCD%CD )
     Allocate ( DCD%CD(DCD%Dimen,DCD%number_rays) )
!
  End Procedure set_Number_Rays
!
  Module Procedure set_DC_Ray
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        If ( Allocated ( DCD%DC ) ) Then
           If ( .not. DCD%DC(ray)%set_Point(array) ) Error Stop "set_Number_Rays: set_Point for array failed"
        Else
           Write (*,*) 'set_DC_Ray, <Direction_Cosine_Data>%DC array is not allocated to <Direction_Cosine_Data>%number_rays'
        End If
     Else
        Write (*,'(3(a,i7))') 'set_DC_Ray passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
     End If
  End Procedure set_DC_Ray
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Length
    d = sqrt ( a*a + b*b + c*c )
  End Procedure Length
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Check_DirCosine
     Real(KIND=rkind) :: Epsilon_Check=0.0_rkind
     If ( ray .ge. 1  .and.  ray .le. DCD%number_rays ) Then
        If ( abs ( 1.0_rkind - DCD%Length ( DCD%DC(ray)%get_Point_real(DCD%l), DCD%DC(ray)%get_Point_real(DCD%m), DCD%DC(ray)%get_Point_real(DCD%n) ) )  .gt.  epsilon(Epsilon_Check)*10.0 ) Then
           Check = .false.
        Else
           Check = .true.
        End If
     Else
        Write (*,'(3(a,i7))') 'Check_DirCosine passed ray number ', ray, ' was not between ', 1, ' and ', DCD%number_rays
     End If
  End Procedure Check_DirCosine
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Read_Direction_Cosines
!
     Use linked_list_data_mod
!
     Integer(KIND=ikind)                           :: LU, i, j
     Character(LEN=1024)                           :: lld_type
     Logical                                       :: adjust
     Type ( LIST_DATA ), Allocatable, Dimension(:) :: data
     Type ( Linked_List_Data )                     :: LLD
!
     lld_type = '01###;:rrr'
     Call LLD%set_Variable_Type ( lld_type, 1024 )
     Open ( newunit=LU, file=FILE, status='old' )
     number_rays = LLD%Read_ll ( LU )
     Close ( unit=LU )
!
     Allocate ( data(number_rays) )
     Call LLD%Fill_ll ( number_rays, data )
!
     DCD%number_rays = number_rays
     If ( Allocated ( DCD%DC ) ) Deallocate ( DCD%DC )
     Allocate ( DCD%DC(DCD%number_rays) )
     Do i = 1, DCD%number_rays
        If ( .not. DCD%DC(i)%set_Point ( data(i)%r ) ) Error Stop "Read_Direction_Cosines: set_Point for data(i)%r failed"
        Call DCD%Renormalize ( i )
     End Do
!
     Deallocate ( data )
!
     Do i = 1, DCD%number_rays
        If ( .not. DCD%Check_DirCosine(i) ) Then
           Write (*,'(a,i7,a,4f20.15)') 'Ray ', i, ' did not sum to one: l,m,n = ', DCD%DC(i)%get_Point_real(DCD%l), DCD%DC(i)%get_Point_real(DCD%m), DCD%DC(i)%get_Point_real(DCD%n), &
                                                                       DCD%Length ( DCD%DC(i)%get_Point_real(DCD%l), DCD%DC(i)%get_Point_real(DCD%m), DCD%DC(i)%get_Point_real(DCD%n) )
           Error Stop "Abort Read_Direction_Cosines"
        End If
     End Do
!
     If ( Allocated ( DCD%CD ) ) Deallocate ( DCD%CD )
     Allocate ( DCD%CD(DCD%Dimen,DCD%number_rays) )
     Open ( newunit=LU, file=FILE, status='old' )
     Do i = 1, DCD%number_rays
        Read ( unit=LU, fmt=* ) (DCD%CD(j,i),j=1,DCD%Dimen)
     End Do
     Close ( unit=LU )
!
   End Procedure Read_Direction_Cosines
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_Direction_Cosines
!
     Integer(KIND=ikind) :: LU, i, num
     Logical             :: internal
!
     If ( Present ( array ) ) Then
        internal = .false.
        num = Size ( array )
     Else
        internal = .true.
        num = DCD%number_rays
     End If
!
     Open ( newunit=LU, file=FILE, status='replace' )
     Do i = 1, num
        If ( internal ) Then
           Write ( unit=LU, fmt='(3(1x,f11.7))' ) DCD%DC(i)%get_Point_real(DCD%l), DCD%DC(i)%get_Point_real(DCD%m), DCD%DC(i)%get_Point_real(DCD%n)
        Else
           Write ( unit=LU, fmt='(3(1x,f11.7))' ) array(i)%get_Point_real(1),      array(i)%get_Point_real(2),      array(i)%get_Point_real(3)
        End If
     End Do
     Close ( unit=LU )
!
  End Procedure Write_Direction_Cosines
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Renormalize
!
     Real(KIND=rkind), Dimension(3) :: temp
!
     temp(:) = DCD%DC(ray)%get_Point_real() 
     temp(:) = temp(:) / sqrt ( dot_product(temp(:),temp(:)) )
     If ( .not. DCD%DC(ray)%set_Point ( temp ) ) Error Stop "Renormalize: set_Point for temp failed"
!
  End Procedure Renormalize
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_c2r
!
     Integer :: i, num
     num = Size(strings)
print '(a,i5,3(1x,3a))', 'Number of strings: ', num, ('-',trim(strings(i)),'-',i=1,num)
     Allocate ( reals(num) )
     Do i = 1, num
        Read ( strings(i), * ) reals(i)
     End Do
!
  End Procedure Convert_c2r
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule direction_cosine_data_smod

# Description

This project manipulates direction cosine distributions for 3D distributions for <l,m,n>.  This is mainly used for ray traced objects used in OLTARIS.  All distribution have the same format.  A user can read or write the distributions.

When read, using a linked list, the distribution is manipulated in two ways.  The first is as a rkind number in 3 dimensions and the values are renormalized to give 1.0_rkind with epsilon(rkind)*10 tolerance.  The second is as a character string so that floating point math will not mess with the actual number.  When uploading XML files into OLTARIS, the underlying OLTARIS checking algorithms do not take into account exact floating point rkind numbers of the direction cosines.  Therefore, the character strings as read in can be used in any XML generator code (see the oltaris_xml project) to satisfy the OLTARIS algorithms.

Currently, GCC 12.1 has compiler issues with `get_CDirCosine ( ray )`.  Therefore, that capability does not exist with any compiler (only `get_CDirCosine ( ray, indx )`).  Further testing needs to be performed with the latest GCC compiler.

# Objects Created

Objects create
- Direction_Cosine_Data

Public functions
- Read_Direction_Cosines ( FILE )
   * FILE   - Char(len=*): the file name of the ray distribution
   * Result - ikind: the number of rays read
- get_Dimen ( )
   * Result - ikind: the number of dimension for the direction cosines = 3
- get_lindex ( )
   * Result - ikind: the index of the l value
- get_mindex ( )
   * Result - ikind: the index of the m value
- get_nindex ( )
   * Result - ikind: the index of the n value
- get_Number_Rays ( )
   * Result - ikind: the number of rays in the distribution
- get_Direction_Cosine ( )
   * Result - (Point_Data), alloc, dimen(:): all the direction cosines in (Point_Data) format
- get_Direction_Cosine ( ray )
   * ray    - ikind: the ray number to retrieve
   * Result - rkind, dimen(3): the <l,m,n> array for that ray
- get_Direction_Cosine ( ray, indx )
   * ray    - ikind: the ray number to retrieve
   * indx   - ikind: the index to retrieve (l, m, or n)
   * Result - rkind: the direction cosine for the ray and indx
- get_CDirCosine ( ray, indx )
   * ray    - ikind: the ray number to retrieve
   * indx   - ikind: the index to retrieve (l, m, or n)
   * Result - Char(:), alloc: the character string of the direction cosine for the ray and indx
- get_CDirCosine ( ray ) *** Not functioning ***
   * ray - ikind: the ray number to retrieve
   * Result - Char(:), alloc, dimen(:): the character strings of the direction cosines for that ray
- Check_DirCosine ( ray )
   * ray    - ikind: the ray number to see if sqrt(l^2+m^2+n^2) is 1.0_rkind to the epsilon(rkind)*10 value
   * Result - logical: if .true.

Public subroutines
- set_Number_Rays ( rays )
   * rays - ikind: the number of rays in the direction cosine set
- set_DirCosine ( ray, array )
   * ray - ikind: the ray number being set
   * array - rkind, dimen(3): the <l,m,n> set that goes with the ray
- Write_Direction_Cosines ( FILE, array )
   * FILE  - Char(len=*): the file name of the ray distribution
   * array - (Point_Data), dimen(:): all the direction cosines in (Point_Data) format dimensioed to the number of rays

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use direction_cosine_data_mod
Use point_data_mod
!
Integer(KIND=ikind)                            :: Number_Rays, ray
Real(KIND=rkind)                               :: ans_elemt
Real(KIND=rkind), Allocatable, Dimension(:)    :: ans_array
Character(LEN=:), Allocatable                  :: ans_char_elemt
Type ( Point_Data )                            :: ans_point
Type ( Point_Data ), Allocatable, Dimension(:) :: ans_point_array
Type ( Direction_Cosine_Data )                 :: DCD
!
Number_Rays = DCD%Read_Direction_Cosines ( 'data.dat' )
!
ans_point_array = DCD%get_DirCosine ( )
!
Call DCD%Write_Direction_Cosines ( 'out.dat', ans_point_array )
!
Do ray = 1, DCD%get_Number_Rays()
   If ( .not. DCD%Check_DirCosines ( ray ) ) Then
!     Write an error message for the ray
   End If
End Do
!
ray = 31
ans_elemt = DCD%get_DirCosine ( ray, DCD%get_mindex() )
!
Allocate ( ans_array ( DCD%get_Dimen() ) )
ans_array = DCD%get_DirCosine ( ray )
!
Allocate ( ans_char_array(LEN=DCD%get_Char_Size()) )
ans_char_elemt = DCD%get_CDirCosine ( ray )
```

# Called Objects

- kind_parameters_mod
- point_data_mod
- linked_list_data_mod

# Testing

No extra testing is needed except to see if the GCC 15 compiler works where the GCC 12 compiler did not.

# Left to do

1. See if the GCC 15 compiler can now compiler `get_CD_Ray` as it failed under GCC 12.1
2. add the rotation check within OLTARIS that fails on rkind geodesic=1.0 direction cosines

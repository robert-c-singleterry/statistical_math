Module statistical_math_data_mod
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Statistical Math: a+/-sa  and  b+/-sb
!     Add: a+b  and  sqrt ( sa    **2 + sb    **2 )
!     Sub: a-b  and  sqrt ( sa    **2 + sb    **2 )
!     Mul: a*b  and  sqrt ( (sa/a)**2 + (sb/b)**2 )
!     Div: a/b  and  sqrt ( (sa/a)**2 + (sb/b)**2 )
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public Statistical_Math_Data_0
  Public Statistical_Math_Data_1
  Public Statistical_Math_Data_2
  Public Statistical_Math_Data_3
  Public Statistical_Math_Data_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!  0D real or scalar data
!
  Type Statistical_Math_Data_0
!
     Private
     Real(KIND=rkind) :: mean, std
!
  Contains
!
! Call a%set_xxx(constant=c)
!
     Procedure, Private ::                set_mean_0
     Procedure, Private ::                set_std_0
     Generic            :: set_mean    => set_mean_0
     Generic            :: set_std     => set_std_0
!
! Call a%get_xxx(c)
!
     Procedure, Private ::                get_mean_0
     Procedure, Private ::                get_std_0
     Generic            :: get_mean    => get_mean_0
     Generic            :: get_std     => get_std_0
!
     Procedure, Private ::                Statistical_Add_000
     Procedure, Private ::                Statistical_Divide_000
     Procedure, Private ::                Statistical_Multiply_000
     Procedure, Private ::                Statistical_Subtract_000
     Generic            :: Operator(+) => Statistical_Add_000
     Generic            :: Operator(/) => Statistical_Divide_000
     Generic            :: Operator(*) => Statistical_Multiply_000
     Generic            :: Operator(-) => Statistical_Subtract_000
!
     Procedure, Private :: Convert_0D_to_1D
     Procedure, Private :: Convert_0D_to_2D
     Procedure, Private :: Convert_0D_to_3D
     Procedure, Private :: Convert_0D_to_4D
!
  End Type Statistical_Math_Data_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_mean_0 ( this, constant )
       Implicit None
       Class ( Statistical_Math_Data_0 ),           Intent(inout) :: this
       Real(KIND=rkind),                            Intent(in)    :: constant
     End Subroutine set_mean_0
!
     Pure Module Subroutine set_std_0 ( this, constant )
       Implicit None
       Class ( Statistical_Math_Data_0 ),           Intent(inout) :: this
       Real(KIND=rkind),                            Intent(in) :: constant
     End Subroutine set_std_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_mean_0 ( this, m )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Real(KIND=rkind),                  Intent(out) :: m
     End Subroutine get_mean_0
!
     Pure Module Subroutine get_std_0 ( this, s )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Real(KIND=rkind),                  Intent(out) :: s
     End Subroutine get_std_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_000 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_0 )             :: c
     End Function Statistical_Add_000
!
     Elemental Module Function Statistical_Divide_000 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_0 )             :: c
     End Function Statistical_Divide_000
!
     Elemental Module Function Statistical_Multiply_000 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_0 )             :: c
     End Function Statistical_Multiply_000
!
     Elemental Module Function Statistical_Subtract_000 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_0 )             :: c
     End Function Statistical_Subtract_000
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 1D array real data
!
  Type Statistical_Math_Data_1
!
     Private
     Real(KIND=rkind), Allocatable, Dimension(:) :: mean, std
!
  Contains
!
! Call a%set_mean ( constant=c, mean_mold=b  ) ; b is a Statistical_Math_1 type
! Call a%set_mean ( constant=c, mean_shape=b ) ; b is a 1D array with and its value is number of elements
! Call a%set_std  ( constant=c, std_mold=b   ) ; b is a Statistical_Math_1 type
! Call a%set_std  ( constant=c, std_shape=b  ) ; b is a 1D array with and its value is number of elements
!   If the mean has been called, mold/shape argument not needed for std
!   If the std  has been called, mold/shape argument not needed for mean
!
! Call a%set_mean ( array=c, mean_mold=b  ) ; b is a Statistical_Math_1 type
! Call a%set_mean ( array=c, mean_shape=b ) ; b is a 1D array and its value is number of elements
! Call a%set_std  ( array=c, std_mold=b   ) ; b is a Statistical_Math_1 type
! Call a%set_std  ( array=c, std_shape=b  ) ; b is a 1D array and its value is number of elements
!   If the mean has been called, mold/shape argument not needed for std
!   If the std  has been called, mold/shape argument not needed for mean
!
! These calls below must be allocated with the set_xxx statements above
!
! Call a%set_mean ( d1=i,            mean=b ) ; sets an element within the 2D array with the scalar mean
! Call a%set_std  ( d1=i, rel_err=b, mean=d ) ; sets an element within the 2D array with the scalar rel_err unless mean is set as a scalar which multiplies rel_err
!
     Procedure, Private ::                set_constant_mean_1, set_array_mean_1, set_elemental_mean_1
     Procedure, Private ::                set_constant_std_1,  set_array_std_1,  set_elemental_std_1
     Generic            :: set_mean    => set_constant_mean_1, set_array_mean_1, set_elemental_mean_1
     Generic            :: set_std     => set_constant_std_1,  set_array_std_1,  set_elemental_std_1
!
! Call a%get_xxx ( c    ) ; c needs to be an allocatable 1D array
! Call a%get_xxx ( i, c ) ; c is a scalar real
!
     Procedure, Private ::                get_array_mean_1,    get_elemental_mean_1
     Procedure, Private ::                get_array_std_1,     get_elemental_std_1
     Generic            :: get_mean    => get_array_mean_1,    get_elemental_mean_1
     Generic            :: get_std     => get_array_std_1,     get_elemental_std_1
!
! Statistical_xxx_nnn = xxx=Add/Divide/Multiply/Subtract and nnn = c = a .op. b where the number is the Statistical_Math_n type
!
     Procedure, Private ::                Statistical_Add_111,      Statistical_Add_110
     Procedure, Private ::                Statistical_Divide_111,   Statistical_Divide_110
     Procedure, Private ::                Statistical_Multiply_111, Statistical_Multiply_110
     Procedure, Private ::                Statistical_Subtract_111, Statistical_Subtract_110
     Generic            :: Operator(+) => Statistical_Add_111,      Statistical_Add_110
     Generic            :: Operator(/) => Statistical_Divide_111,   Statistical_Divide_110
     Generic            :: Operator(*) => Statistical_Multiply_111, Statistical_Multiply_110
     Generic            :: Operator(-) => Statistical_Subtract_111, Statistical_Subtract_110
!
! Sum_Reduce_nn ( T/F ) = Reducing from rank 1 to rank 0 (scalar) summing on the .true. index which must be present
!
     Procedure, Private :: Sum_Reduce_mean_10, Sum_Reduce_std_10
     Procedure :: Sum_Reduce_10
!
! Procedures to convert a rank 1 (1D) type to a rank 2 (2D) type by row or column
!
     Procedure, Private :: Convert_1D_to_2D
!
  End Type Statistical_Math_Data_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_constant_mean_1 ( this, constant, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_1 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in)    :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_1 ),  Optional, Intent(in)    :: mean_mold
     End Subroutine set_constant_mean_1
!
     Pure Module Subroutine set_constant_std_1 ( this, constant, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_1 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in) :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in) :: std_shape
       Type ( Statistical_Math_Data_1 ),  Optional, Intent(in) :: std_mold
     End Subroutine set_constant_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_array_mean_1 ( this, array, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_1 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:),             Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:) ,  Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_1 ),    Optional, Intent(in)    :: mean_mold
     End Subroutine set_array_mean_1
!
     Pure Module Subroutine set_array_std_1 ( this, array, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_1 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:),             Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:),   Optional, Intent(in)    :: std_shape
       Type ( Statistical_Math_Data_1 ),    Optional, Intent(in)    :: std_mold
     End Subroutine set_array_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_elemental_mean_1 ( this, d1, mean )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(inout) :: this
       Integer(KIND=ikind),               Intent(in)    :: d1
       Real   (KIND=rkind),               Intent(in)    :: mean
     End Subroutine set_elemental_mean_1
!
     Pure Module Subroutine set_elemental_std_1 ( this, d1, rel_err, mean )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(inout) :: this
       Integer(KIND=ikind),               Intent(in)    :: d1
       Real   (KIND=rkind),               Intent(in)    :: rel_err
       Real   (KIND=rkind), Optional,     Intent(in)    :: mean
     End Subroutine set_elemental_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_array_mean_1 ( this, m )
       Implicit None
       Class ( Statistical_Math_Data_1 ),           Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out) :: m
     End Subroutine get_array_mean_1
!
     Pure Module Subroutine get_array_std_1 ( this, s )
       Implicit None
       Class ( Statistical_Math_Data_1 ),           Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(out) :: s
     End Subroutine get_array_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_elemental_mean_1 ( this, d1, m )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1
       Real   (KIND=rkind),               Intent(out) :: m
     End Subroutine get_elemental_mean_1
!
     Pure Module Subroutine get_elemental_std_1 ( this, d1, s )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1
       Real   (KIND=rkind),               Intent(out) :: s
     End Subroutine get_elemental_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_111 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Add_111
!
     Elemental Module Function Statistical_Divide_111 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Divide_111
!
     Elemental Module Function Statistical_Multiply_111 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Multiply_111
!
     Elemental Module Function Statistical_Subtract_111 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Subtract_111
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_110 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Add_110
!
     Elemental Module Function Statistical_Divide_110 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Divide_110
!
     Elemental Module Function Statistical_Multiply_110 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Multiply_110
!
     Elemental Module Function Statistical_Subtract_110 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_1 )             :: c
     End Function Statistical_Subtract_110
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_10 ( in1D, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: in1D
       Integer,                           Intent(in) :: pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_10
!
     Module Function Sum_Reduce_std_10 ( in1D, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in) :: in1D
       Integer,                           Intent(in) :: pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_10
!
     Module Function Sum_Reduce_10 ( in1D, d1 ) Result ( out0D )
       Class ( Statistical_Math_Data_1 ), Intent(in) :: in1D
       Logical,                           Intent(in) :: d1
       Type  ( Statistical_Math_Data_0 )             :: out0D
     End Function Sum_Reduce_10
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 2D array real data
!
  Type Statistical_Math_Data_2
!
     Private
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: mean, std
!
  Contains
!
! These all allocate the mean or std arrays inside the structure and fill them with a constant or an array
!
! Call a%set_mean ( constant=c, mean_mold=b  ) ; b is a Statistical_Math_2 type
! Call a%set_mean ( constant=c, mean_shape=b ) ; b is a 2D array with and its value is number of elements
! Call a%set_std  ( constant=c, std_mold=b   ) ; b is a Statistical_Math_2 type
! Call a%set_std  ( constant=c, std_shape=b  ) ; b is a 2D array with and its value is number of elements
!
! Call a%set_mean ( array=c, mean_mold=b  ) ; b is a Statistical_Math_2 type
! Call a%set_mean ( array=c, mean_shape=b ) ; b is a 2D array and its value is number of elements
! Call a%set_std  ( array=c, std_mold=b   ) ; b is a Statistical_Math_2 type
! Call a%set_std  ( array=c, std_shape=b  ) ; b is a 2D array and its value is number of elements
!
! If the mean has been called, mold/shape argument not needed for std
! If the std  has been called, mold/shape argument not needed for mean
!
! These calls below must be allocated with the set_xxx statements above
!
! Call a%set_mean ( d1=i, d2=j,            mean=b ) ; sets an element within the 2D array with the scalar mean
! Call a%set_std  ( d1=i, d2=j, rel_err=b, mean=d ) ; sets an element within the 2D array with the scalar rel_err unless mean is set as a scalar which multiplies rel_err
!
! Call a%set_mean ( l1=T/F. l2=F/T, d=i,            mean=d ) ; .true. dimension is set with 1D arrray mean in the d position in the 2nd dimension
! Call a%set_std  ( l1=T/F. l2=F/T, d=i, rel_err=b, mean=d ) ; .true. dimension is set with 1D arrray rel_err in the d position in the 2nd dimension unless mean is set with a 1D array which multiplies rel_err
!
     Procedure, Private ::                 set_constant_mean_2, set_array_mean_2, set_elemental_mean_2, set_column_mean_2
     Procedure, Private ::                 set_constant_std_2,  set_array_std_2,  set_elemental_std_2,  set_column_std_2
     Generic            :: set_mean     => set_constant_mean_2, set_array_mean_2, set_elemental_mean_2, set_column_mean_2
     Generic            :: set_std      => set_constant_std_2,  set_array_std_2,  set_elemental_std_2,  set_column_std_2
!
! Call a%get_xxx ( c      )         ; c is an allocatable 2D array
! Call a%get_xxx ( i, j, c )        ; c is a scalar real
! Call a%get_xxx ( T/F, F/T, d, c ) ; c is an allocatable 1D array and the .true. dimension is set with the d being the position of the other dimension
!
     Procedure, Private ::                 get_array_mean_2, get_elemental_mean_2, get_column_mean_2
     Procedure, Private ::                 get_array_std_2,  get_elemental_std_2,  get_column_std_2
     Generic            :: get_mean     => get_array_mean_2, get_elemental_mean_2, get_column_mean_2
     Generic            :: get_std      => get_array_std_2,  get_elemental_std_2,  get_column_std_2
!
! Statistical_xxx_nnn = xxx=Add/Divide/Multiply/Subtract and nnn = c = a .op. b where the number is the Statistical_Math_n type
!
     Procedure, Private ::                 Statistical_Add_222,      Statistical_Add_221,      Statistical_Add_220
     Procedure, Private ::                 Statistical_Divide_222,   Statistical_Divide_221,   Statistical_Divide_220
     Procedure, Private ::                 Statistical_Multiply_222, Statistical_Multiply_221, Statistical_Multiply_220
     Procedure, Private ::                 Statistical_Subtract_222, Statistical_Subtract_221, Statistical_Subtract_220
     Generic            :: Operator(+)  => Statistical_Add_222,      Statistical_Add_221,      Statistical_Add_220
     Generic            :: Operator(/)  => Statistical_Divide_222,   Statistical_Divide_221,   Statistical_Divide_220
     Generic            :: Operator(*)  => Statistical_Multiply_222, Statistical_Multiply_221, Statistical_Multiply_220
     Generic            :: Operator(-)  => Statistical_Subtract_222, Statistical_Subtract_221, Statistical_Subtract_220
!
! Sum_Reduce_nn ( T/F, F/T ) = Reducing from rank 2 to rank 1 or 0 summing on the .true. index which must be present for Sum_Reduce_20
!
     Procedure, Private :: Sum_Reduce_mean_20, Sum_Reduce_std_20
     Procedure, Private :: Sum_Reduce_mean_21, Sum_Reduce_std_21
     Procedure          :: Sum_Reduce_20
     Procedure          :: Sum_Reduce_21
!
! Procedures to convert a rank 2 (2D) type to a rank 4 (4D) type by block duplication through ranks 3 and 4
!
     Procedure, Private :: Convert_2D_to_4D
!
  End Type Statistical_Math_Data_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_constant_mean_2 ( this, constant, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_2 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in)    :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_2 ),  Optional, Intent(in)    :: mean_mold
     End Subroutine set_constant_mean_2
!
     Pure Module Subroutine set_constant_std_2 ( this, constant, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_2 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in) :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in) :: std_shape
       Type ( Statistical_Math_Data_2 ),  Optional, Intent(in) :: std_mold
     End Subroutine set_constant_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_array_mean_2 ( this, array, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_2 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:),           Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:) ,  Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_2 ),    Optional, Intent(in)    :: mean_mold
     End Subroutine set_array_mean_2
!
     Pure Module Subroutine set_array_std_2 ( this, array, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_2 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:),           Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:),   Optional, Intent(in)    :: std_shape
       Type ( Statistical_Math_Data_2 ),    Optional, Intent(in)    :: std_mold
     End Subroutine set_array_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_elemental_mean_2 ( this, d1, d2, mean )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(inout) :: this
       Integer(KIND=ikind),               Intent(in)    :: d1, d2
       Real   (KIND=rkind),               Intent(in)    :: mean
     End Subroutine set_elemental_mean_2
!
     Pure Module Subroutine set_elemental_std_2 ( this, d1, d2, rel_err, mean )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(inout) :: this
       Integer(KIND=ikind),               Intent(in)    :: d1, d2
       Real   (KIND=rkind),               Intent(in)    :: rel_err
       Real   (KIND=rkind), Optional,     Intent(in)    :: mean
     End Subroutine set_elemental_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_column_mean_2 ( this, l1, l2, d, mean )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(inout) :: this
       Logical,                           Intent(in)    :: l1, l2
       Integer(KIND=ikind),               Intent(in)    :: d
       Real   (KIND=rkind), Dimension(:), Intent(in)    :: mean
     End Subroutine set_column_mean_2
!
     Pure Module Subroutine set_column_std_2 ( this, l1, l2, d, rel_err, mean )
       Implicit None
       Class ( Statistical_Math_Data_2 ),           Intent(inout) :: this
       Logical,                                     Intent(in)    :: l1, l2
       Integer(KIND=ikind),                         Intent(in)    :: d
       Real   (KIND=rkind),           Dimension(:), Intent(in)    :: rel_err
       Real   (KIND=rkind), Optional, Dimension(:), Intent(in)    :: mean
     End Subroutine set_column_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_array_mean_2 ( this, m )
       Implicit None
       Class ( Statistical_Math_Data_2 ),             Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(out) :: m
     End Subroutine get_array_mean_2
!
     Pure Module Subroutine get_array_std_2 ( this, s )
       Implicit None
       Class ( Statistical_Math_Data_2 ),             Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(out) :: s
     End Subroutine get_array_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_elemental_mean_2 ( this, d1, d2, m )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2
       Real   (KIND=rkind),               Intent(out) :: m
     End Subroutine get_elemental_mean_2
!
     Pure Module Subroutine get_elemental_std_2 ( this, d1, d2, s )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2
       Real   (KIND=rkind),               Intent(out) :: s
     End Subroutine get_elemental_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_column_mean_2 ( this, l1, l2, d, m )
       Implicit None
       Class ( Statistical_Math_Data_2 ),              Intent(in)  :: this
       Logical,                                        Intent(in)  :: l1, l2
       Integer(KIND=ikind),                            Intent(in)  :: d
       Real   (KIND=rkind), Allocatable, Dimension(:), Intent(out) :: m
     End Subroutine get_column_mean_2
!
     Pure Module Subroutine get_column_std_2 ( this, l1, l2, d, s )
       Implicit None
       Class ( Statistical_Math_Data_2 ),              Intent(in)  :: this
       Logical,                                        Intent(in)  :: l1, l2
       Integer(KIND=ikind),                            Intent(in)  :: d
       Real   (KIND=rkind), Allocatable, Dimension(:), Intent(out) :: s
     End Subroutine get_column_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_222 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Add_222
!
     Elemental Module Function Statistical_Divide_222 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Divide_222
!
     Elemental Module Function Statistical_Multiply_222 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Multiply_222
!
     Elemental Module Function Statistical_Subtract_222 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Subtract_222
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_221 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Add_221
!
     Elemental Module Function Statistical_Divide_221 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Divide_221
!
     Elemental Module Function Statistical_Multiply_221 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Multiply_221
!
     Elemental Module Function Statistical_Subtract_221 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_1 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Subtract_221
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_220 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Add_220
!
     Elemental Module Function Statistical_Divide_220 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Divide_220
!
     Elemental Module Function Statistical_Multiply_220 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Multiply_220
!
     Elemental Module Function Statistical_Subtract_220 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_2 )             :: c
     End Function Statistical_Subtract_220
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_20 ( in2D, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_20
!
     Module Function Sum_Reduce_std_20 ( in2D, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_20
!
     Module Function Sum_Reduce_20 ( in2D, d1, d2 ) Result ( out0D )
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Logical,                           Intent(in) :: d1, d2
       Type  ( Statistical_Math_Data_0 )             :: out0D
     End Function Sum_Reduce_20
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_21 ( in2D, id1, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_21
!
     Module Function Sum_Reduce_std_21 ( in2D, id1, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_21
!
     Module Function Sum_Reduce_21 ( in2D, d1, d2 ) Result ( out1D )
       Class ( Statistical_Math_Data_2 ), Intent(in) :: in2D
       Logical,                           Intent(in) :: d1, d2
       Type  ( Statistical_Math_Data_1 )             :: out1D
     End Function Sum_Reduce_21
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 3D array real data
!
  Type Statistical_Math_Data_3
!
     Private
     Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: mean, std
!
  Contains
!
! These all allocate the mean or std arrays inside the structure and fill them with a constant or an array
!
! Call a%set_mean ( constant=c, mean_mold=b  ) ; b is a Statistical_Math_3 type
! Call a%set_mean ( constant=c, mean_shape=b ) ; b is a 3D array with and its value is number of elements
! Call a%set_std  ( constant=c, std_mold=b   ) ; b is a Statistical_Math_3 type
! Call a%set_std  ( constant=c, std_shape=b  ) ; b is a 3D array with and its value is number of elements
!
! Call a%set_mean ( array=c, mean_mold=b  ) ; b is a Statistical_Math_3 type
! Call a%set_mean ( array=c, mean_shape=b ) ; b is a 3D array and its value is number of elements
! Call a%set_std  ( array=c, std_mold=b   ) ; b is a Statistical_Math_3 type
! Call a%set_std  ( array=c, std_shape=b  ) ; b is a 3D array and its value is number of elements
!
! If the mean has been called, mold/shape argument not needed for std
! If the std  has been called, mold/shape argument not needed for mean
!
     Procedure, Private ::             set_constant_mean_3, set_array_mean_3
     Procedure, Private ::             set_constant_std_3,  set_array_std_3
     Generic            :: set_mean => set_constant_mean_3, set_array_mean_3
     Generic            :: set_std  => set_constant_std_3,  set_array_std_3
!
! Call a%get_xxx ( c      )     ; c is an allocatable 3D array
! Call a%get_xxx ( i, j, k, c ) ; c is a scalar real
!
     Procedure, Private ::             get_array_mean_3, get_elemental_mean_3
     Procedure, Private ::             get_array_std_3,  get_elemental_std_3
     Generic            :: get_mean => get_array_mean_3, get_elemental_mean_3
     Generic            :: get_std  => get_array_std_3,  get_elemental_std_3
!
! Statistical_xxx_nnn = xxx=Add/Divide/Multiply/Subtract and nnn = c = a .op. b where the number is the Statistical_Math_n type
!
     Procedure, Private ::                 Statistical_Add_333,      Statistical_Add_330
     Procedure, Private ::                 Statistical_Divide_333,   Statistical_Divide_330
     Procedure, Private ::                 Statistical_Multiply_333, Statistical_Multiply_330
     Procedure, Private ::                 Statistical_Subtract_333, Statistical_Subtract_330
     Generic            :: Operator(+)  => Statistical_Add_333,      Statistical_Add_330
     Generic            :: Operator(/)  => Statistical_Divide_333,   Statistical_Divide_330
     Generic            :: Operator(*)  => Statistical_Multiply_333, Statistical_Multiply_330
     Generic            :: Operator(-)  => Statistical_Subtract_333, Statistical_Subtract_330
!
! Sum_Reduce_nn ( T/F, F/T, T/F ) = Reducing from rank 3 to rank 2, 1 or 0 summing on the .true. index which must be present for Sum_Reduce_30
!
     Procedure, Private :: Sum_Reduce_mean_30, Sum_Reduce_std_30
     Procedure, Private :: Sum_Reduce_mean_31, Sum_Reduce_std_31
     Procedure, Private :: Sum_Reduce_mean_32, Sum_Reduce_std_32
     Procedure          :: Sum_Reduce_30
     Procedure          :: Sum_Reduce_31
     Procedure          :: Sum_Reduce_32
!
  End Type Statistical_Math_Data_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_constant_mean_3 ( this, constant, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_3 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in)    :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_3 ),  Optional, Intent(in)    :: mean_mold
     End Subroutine set_constant_mean_3
!
     Pure Module Subroutine set_constant_std_3 ( this, constant, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_3 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in) :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in) :: std_shape
       Type ( Statistical_Math_Data_3 ),  Optional, Intent(in) :: std_mold
     End Subroutine set_constant_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_array_mean_3 ( this, array, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_3 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:,:),         Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:) ,  Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_3 ),    Optional, Intent(in)    :: mean_mold
     End Subroutine set_array_mean_3
!
     Pure Module Subroutine set_array_std_3 ( this, array, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_3 ),             Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:,:),         Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:),   Optional, Intent(in)    :: std_shape
       Type ( Statistical_Math_Data_3 ),    Optional, Intent(in)    :: std_mold
     End Subroutine set_array_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_array_mean_3 ( this, m )
       Implicit None
       Class ( Statistical_Math_Data_3 ),               Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:,:), Intent(out) :: m
     End Subroutine get_array_mean_3
!
     Pure Module Subroutine get_array_std_3 ( this, s )
       Implicit None
       Class ( Statistical_Math_Data_3 ),               Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:,:), Intent(out) :: s
     End Subroutine get_array_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_elemental_mean_3 ( this, d1, d2, d3, m )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2, d3
       Real   (KIND=rkind),               Intent(out) :: m
     End Subroutine get_elemental_mean_3
!
     Pure Module Subroutine get_elemental_std_3 ( this, d1, d2, d3, s )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2, d3
       Real   (KIND=rkind),               Intent(out) :: s
     End Subroutine get_elemental_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_333 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_3 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Add_333
!
     Elemental Module Function Statistical_Divide_333 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_3 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Divide_333
!
     Elemental Module Function Statistical_Multiply_333 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_3 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Multiply_333
!
     Elemental Module Function Statistical_Subtract_333 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_3 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Subtract_333
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_330 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Add_330
!
     Elemental Module Function Statistical_Divide_330 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Divide_330
!
     Elemental Module Function Statistical_Multiply_330 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Multiply_330
!
     Elemental Module Function Statistical_Subtract_330 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_3 )             :: c
     End Function Statistical_Subtract_330
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_30 ( in3D, pd1, pd2, pd3 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2, pd3
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_30
!
     Module Function Sum_Reduce_std_30 ( in3D, pd1, pd2, pd3 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2, pd3
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_30
!
     Module Function Sum_Reduce_30 ( in3D, d1, d2, d3 ) Result ( out0D )
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Logical,                           Intent(in) :: d1, d2, d3
       Type  ( Statistical_Math_Data_0 )             :: out0D
     End Function Sum_Reduce_30
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_31 ( in3D, id1, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_31
!
     Module Function Sum_Reduce_std_31 ( in3D, id1, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_31
!
     Module Function Sum_Reduce_31 ( in3D, d1, d2, d3 ) Result ( out1D )
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Logical,                           Intent(in) :: d1, d2, d3
       Type  ( Statistical_Math_Data_1 )             :: out1D
     End Function Sum_Reduce_31
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_32 ( in3D, id1, id2, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_32
!
     Module Function Sum_Reduce_std_32 ( in3D, id1, id2, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_32
!
     Module Function Sum_Reduce_32 ( in3D, d1, d2, d3 ) Result ( out2D )
       Class ( Statistical_Math_Data_3 ), Intent(in) :: in3D
       Logical,                           Intent(in) :: d1, d2, d3
       Type  ( Statistical_Math_Data_2 )             :: out2D
     End Function Sum_Reduce_32
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 4D real data
!
  Type Statistical_Math_Data_4
!
     Private
     Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: mean, std
!
  Contains
!
! These all allocate the mean or std arrays inside the structure and fill them with a constant or an array
!
! Call a%set_mean ( constant=c, mean_mold=b  ) ; b is a Statistical_Math_4 type
! Call a%set_mean ( constant=c, mean_shape=b ) ; b is a 4D array with and its value is number of elements
! Call a%set_std  ( constant=c, std_mold=b   ) ; b is a Statistical_Math_4 type
! Call a%set_std  ( constant=c, std_shape=b  ) ; b is a 4D array with and its value is number of elements
!
! Call a%set_mean ( array=c, mean_mold=b  ) ; b is a Statistical_Math_4 type
! Call a%set_mean ( array=c, mean_shape=b ) ; b is a 4D array and its value is number of elements
! Call a%set_std  ( array=c, std_mold=b   ) ; b is a Statistical_Math_4 type
! Call a%set_std  ( array=c, std_shape=b  ) ; b is a 4D array and its value is number of elements
!
! If the mean has been called, mold/shape argument not needed for std
! If the std  has been called, mold/shape argument not needed for mean
!
     Procedure, Private ::                set_constant_mean_4, set_array_mean_4
     Procedure, Private ::                set_constant_std_4,  set_array_std_4
     Generic            :: set_mean    => set_constant_mean_4, set_array_mean_4
     Generic            :: set_std     => set_constant_std_4,  set_array_std_4
!
! Call a%get_xxx ( c      )        ; c is an allocatable 4D array
! Call a%get_xxx ( i, j, k, m, c ) ; c is a scalar real
!
     Procedure, Private ::                get_array_mean_4, get_elemental_mean_4
     Procedure, Private ::                get_array_std_4,  get_elemental_std_4
     Generic            :: get_mean    => get_array_mean_4, get_elemental_mean_4
     Generic            :: get_std     => get_array_std_4,  get_elemental_std_4
!
! Statistical_xxx_nnn = xxx=Add/Divide/Multiply/Subtract and nnn = c = a .op. b where the number is the Statistical_Math_n type
!
     Procedure, Private ::                Statistical_Add_444,      Statistical_Add_442,      Statistical_Add_440
     Procedure, Private ::                Statistical_Divide_444,   Statistical_Divide_442,   Statistical_Divide_440
     Procedure, Private ::                Statistical_Multiply_444, Statistical_Multiply_442, Statistical_Multiply_440
     Procedure, Private ::                Statistical_Subtract_444, Statistical_Subtract_442, Statistical_Subtract_440
     Generic            :: Operator(+) => Statistical_Add_444,      Statistical_Add_442,      Statistical_Add_440
     Generic            :: Operator(/) => Statistical_Divide_444,   Statistical_Divide_442,   Statistical_Divide_440
     Generic            :: Operator(*) => Statistical_Multiply_444, Statistical_Multiply_442, Statistical_Multiply_440
     Generic            :: Operator(-) => Statistical_Subtract_444, Statistical_Subtract_442, Statistical_Subtract_440
!
! Sum_Reduce_nn ( T/F, F/T, T/F, F/T ) = Reducing from rank 4 to rank 2, 1 or 0 summing on the .true. index which must be present for Sum_Reduce_40
!
     Procedure, Private :: Sum_Reduce_mean_40, Sum_Reduce_std_40
     Procedure, Private :: Sum_Reduce_mean_41, Sum_Reduce_std_41
     Procedure, Private :: Sum_Reduce_mean_42, Sum_Reduce_std_42
     Procedure, Private :: Sum_Reduce_mean_43, Sum_Reduce_std_43
     Procedure          :: Sum_Reduce_40
     Procedure          :: Sum_Reduce_41
     Procedure          :: Sum_Reduce_42
     Procedure          :: Sum_Reduce_43
!
  End Type Statistical_Math_Data_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_constant_mean_4 ( this, constant, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_4 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in)    :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_4 ),  Optional, Intent(in)    :: mean_mold
     End Subroutine set_constant_mean_4
!
     Pure Module Subroutine set_constant_std_4 ( this, constant, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_4 ),           Intent(inout) :: this
       Real   (KIND=rkind),                         Intent(in) :: constant
       Integer(KIND=ikind), Dimension(:), Optional, Intent(in) :: std_shape
       Type ( Statistical_Math_Data_4 ),  Optional, Intent(in) :: std_mold
     End Subroutine set_constant_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine set_array_mean_4 ( this, array, mean_shape, mean_mold )
       Implicit None
       Class ( Statistical_Math_Data_4 ),                 Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:,:,:),           Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:) ,      Optional, Intent(in)    :: mean_shape
       Type ( Statistical_Math_Data_4 ),        Optional, Intent(in)    :: mean_mold
     End Subroutine set_array_mean_4
!
     Pure Module Subroutine set_array_std_4 ( this, array, std_shape, std_mold )
       Implicit None
       Class ( Statistical_Math_Data_4 ),                 Intent(inout) :: this
       Real   (KIND=rkind), Dimension(:,:,:,:),           Intent(in)    :: array
       Integer(KIND=ikind), Dimension(:),       Optional, Intent(in)    :: std_shape
       Type ( Statistical_Math_Data_4 ),        Optional, Intent(in)    :: std_mold
     End Subroutine set_array_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_array_mean_4 ( this, m )
       Implicit None
       Class ( Statistical_Math_Data_4 ),                 Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:), Intent(out) :: m
     End Subroutine get_array_mean_4
!
     Pure Module Subroutine get_array_std_4 ( this, s )
       Implicit None
       Class ( Statistical_Math_Data_4 ),                 Intent(in)  :: this
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:), Intent(out) :: s
     End Subroutine get_array_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Pure Module Subroutine get_elemental_mean_4 ( this, d1, d2, d3, d4, m )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2, d3, d4
       Real   (KIND=rkind),               Intent(out) :: m
     End Subroutine get_elemental_mean_4
!
     Pure Module Subroutine get_elemental_std_4 ( this, d1, d2, d3, d4, s )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in)  :: this
       Integer(KIND=ikind),               Intent(in)  :: d1, d2, d3, d4
       Real   (KIND=rkind),               Intent(out) :: s
     End Subroutine get_elemental_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_444 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_4 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Add_444
!
     Elemental Module Function Statistical_Divide_444 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_4 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Divide_444
!
     Elemental Module Function Statistical_Multiply_444 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_4 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Multiply_444
!
     Elemental Module Function Statistical_Subtract_444 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_4 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Subtract_444
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_442 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Add_442
!
     Elemental Module Function Statistical_Divide_442 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Divide_442
!
     Elemental Module Function Statistical_Multiply_442 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Multiply_442
!
     Elemental Module Function Statistical_Subtract_442 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_2 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Subtract_442
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Statistical_Add_440 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Add_440
!
     Elemental Module Function Statistical_Divide_440 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Divide_440
!
     Elemental Module Function Statistical_Multiply_440 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Multiply_440
!
     Elemental Module Function Statistical_Subtract_440 ( a, b ) Result ( c )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: a
       Type  ( Statistical_Math_Data_0 ), Intent(in) :: b
       Type  ( Statistical_Math_Data_4 )             :: c
     End Function Statistical_Subtract_440
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_40 ( in4D, pd1, pd2, pd3, pd4 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2, pd3, pd4
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_40
!
     Module Function Sum_Reduce_std_40 ( in4D, pd1, pd2, pd3, pd4 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: pd1, pd2, pd3, pd4
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_40
!
     Module Function Sum_Reduce_40 ( in4D, d1, d2, d3, d4 ) Result ( out0D )
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Logical,                           Intent(in) :: d1, d2, d3, d4
       Type  ( Statistical_Math_Data_0 )             :: out0D
     End Function Sum_Reduce_40
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_41 ( in4D, id1, pd1, pd2, pd3 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1, pd2, pd3
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_41
!
     Module Function Sum_Reduce_std_41 ( in4D, id1, pd1, pd2, pd3 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, pd1, pd2, pd3
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_41
!
     Module Function Sum_Reduce_41 ( in4D, d1, d2, d3, d4 ) Result ( out1D )
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Logical,                           Intent(in) :: d1, d2, d3, d4
       Type  ( Statistical_Math_Data_1 )             :: out1D
     End Function Sum_Reduce_41
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_42 ( in4D, id1, id2, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_42
!
     Module Function Sum_Reduce_std_42 ( in4D, id1, id2, pd1, pd2 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, pd1, pd2
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_42
!
     Module Function Sum_Reduce_42 ( in4D, d1, d2, d3, d4 ) Result ( out2D )
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Logical,                           Intent(in) :: d1, d2, d3, d4
       Type  ( Statistical_Math_Data_2 )             :: out2D
     End Function Sum_Reduce_42
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Sum_Reduce_mean_43 ( in4D, id1, id2, id3, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, id3, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_mean_43
!
     Module Function Sum_Reduce_std_43 ( in4D, id1, id2, id3, pd1 ) Result ( out )
       Implicit None
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Integer(KIND=ikind),               Intent(in) :: id1, id2, id3, pd1
       Real(KIND=rkind)                              :: out
     End Function Sum_Reduce_std_43
!
     Module Function Sum_Reduce_43 ( in4D, d1, d2, d3, d4 ) Result ( out3D )
       Class ( Statistical_Math_Data_4 ), Intent(in) :: in4D
       Logical,                           Intent(in) :: d1, d2, d3, d4
       Type  ( Statistical_Math_Data_3 )             :: out3D
     End Function Sum_Reduce_43
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Convert_0D_to_1D ( this, mold1D ) Result ( out1D )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_1 ), Intent(in)  :: mold1D
       Type  ( Statistical_Math_Data_1 )              :: out1D
     End Function Convert_0D_to_1D
!
     Elemental Module Function Convert_0D_to_2D ( this, mold2D ) Result ( out2D )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_2 ), Intent(in)  :: mold2D
       Type  ( Statistical_Math_Data_2 )              :: out2D
     End Function Convert_0D_to_2D
!
     Elemental Module Function Convert_0D_to_3D ( this, mold3D ) Result ( out3D )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_3 ), Intent(in)  :: mold3D
       Type  ( Statistical_Math_Data_3 )              :: out3D
     End Function Convert_0D_to_3D
!
     Elemental Module Function Convert_0D_to_4D ( this, mold4D ) Result ( out4D )
       Implicit None
       Class ( Statistical_Math_Data_0 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_4 ), Intent(in)  :: mold4D
       Type  ( Statistical_Math_Data_4 )              :: out4D
     End Function Convert_0D_to_4D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Convert_1D_to_2D ( this, mold2D ) Result ( out2D )
       Implicit None
       Class ( Statistical_Math_Data_1 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_2 ), Intent(in)  :: mold2D
       Type  ( Statistical_Math_Data_2 )              :: out2D
     End Function Convert_1D_to_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Elemental Module Function Convert_2D_to_4D ( this, mold4D ) Result ( out4D )
       Implicit None
       Class ( Statistical_Math_Data_2 ), Intent(in)  :: this
       Type  ( Statistical_Math_Data_4 ), Intent(in)  :: mold4D
       Type  ( Statistical_Math_Data_4 )              :: out4D
     End Function Convert_2D_to_4D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module statistical_math_data_mod

Submodule ( statistical_math_data_mod ) statistical_math_multiply_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Multiply_000
    c%mean = a%mean * b%mean
    If ( a%mean .ne. 0.0_rkind  .and.  b%mean .ne. 0.0_rkind ) Then
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (b%std/b%mean)**2 )
    Else
       c%std = 0.0_rkind
    End If
  End Procedure Statistical_Multiply_000
!
  Module Procedure Statistical_Multiply_111
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * b%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  b%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (b%std/b%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_111
!
  Module Procedure Statistical_Multiply_222
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * b%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  b%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (b%std/b%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_222
!
  Module Procedure Statistical_Multiply_333
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * b%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  b%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (b%std/b%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_333
!
  Module Procedure Statistical_Multiply_444
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * b%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  b%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (b%std/b%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_444
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Multiply_110
    Type ( Statistical_Math_Data_1 ) :: T
    T = b%Convert_0D_to_1D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_110
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Multiply_220
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_0D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_220
!
  Module Procedure Statistical_Multiply_221
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_1D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_221
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Multiply_330
    Type ( Statistical_Math_Data_3 ) :: T
    T = b%Convert_0D_to_3D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_330
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Multiply_440
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_0D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_440
!
  Module Procedure Statistical_Multiply_442
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_2D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean * T%mean
    Where ( a%mean .ne. 0.0_rkind  .and.  T%mean .ne. 0.0_rkind )
       c%std  = c%mean * SQRT ( (a%std/a%mean)**2 + (T%std/T%mean)**2 )
    Else Where
       c%std = 0.0_rkind
    End Where
  End Procedure Statistical_Multiply_442
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule statistical_math_multiply_smod

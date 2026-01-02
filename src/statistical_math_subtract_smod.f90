Submodule ( statistical_math_data_mod ) statistical_math_subtract_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Subtract_000
    c%mean = a%mean - b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Subtract_000
!
  Module Procedure Statistical_Subtract_111
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Subtract_111
!
  Module Procedure Statistical_Subtract_222
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Subtract_222
!
  Module Procedure Statistical_Subtract_333
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Subtract_333
!
  Module Procedure Statistical_Subtract_444
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Subtract_444
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Subtract_110
    Type ( Statistical_Math_Data_1 ) :: T
    T = b%Convert_0D_to_1D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_110
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Subtract_220
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_0D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_220
!
  Module Procedure Statistical_Subtract_221
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_1D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_221
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Subtract_330
    Type ( Statistical_Math_Data_3 ) :: T
    T = b%Convert_0D_to_3D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_330
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Subtract_440
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_0D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_440
!
  Module Procedure Statistical_Subtract_442
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_2D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean - T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Subtract_442
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule statistical_math_subtract_smod

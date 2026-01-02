Submodule ( statistical_math_data_mod ) statistical_math_add_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Add_000
    c%mean = a%mean + b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Add_000
!
  Module Procedure Statistical_Add_111
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Add_111
!
  Module Procedure Statistical_Add_222
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Add_222
!
  Module Procedure Statistical_Add_333
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Add_333
!
  Module Procedure Statistical_Add_444
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + b%mean
    c%std  = SQRT ( a%std**2 + b%std**2 )
  End Procedure Statistical_Add_444
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Add_110
    Type ( Statistical_Math_Data_1 ) :: T
    T = b%Convert_0D_to_1D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_110
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Add_220
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_0D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_220
!
  Module Procedure Statistical_Add_221
    Type ( Statistical_Math_Data_2 ) :: T
    T = b%Convert_1D_to_2D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_221
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Add_330
    Type ( Statistical_Math_Data_3 ) :: T
    T = b%Convert_0D_to_3D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_330
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Statistical_Add_440
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_0D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_440
!
  Module Procedure Statistical_Add_442
    Type ( Statistical_Math_Data_4 ) :: T
    T = b%Convert_2D_to_4D ( a )
    Allocate ( c%mean, mold=a%mean )
    Allocate ( c%std,  mold=c%mean )
    c%mean = a%mean + T%mean
    c%std  = SQRT ( a%std**2 + T%std**2 )
  End Procedure Statistical_Add_442
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_10
    Integer :: i
    out = 0.0_rkind
    Do i = lbound(in1D%mean,dim=pd1), ubound(in1D%mean,dim=pd1)
       out = out + in1D%mean(i)
    End Do
  End Procedure Sum_Reduce_mean_10
!
  Module Procedure Sum_Reduce_std_10
    Integer :: i
    out = 0.0_rkind
    Do i = lbound(in1D%mean,dim=pd1), ubound(in1D%mean,dim=pd1)
       out = SQRT ( in1D%std(i)**2 + out**2 )
    End Do
  End Procedure Sum_Reduce_std_10
!
  Module Procedure Sum_Reduce_10
    Integer(KIND=ikind) :: pd1
    If ( d1 ) Then
       pd1 = 1
    Else
       Write (*,*) 'The input needs to be true'
       Error Stop "Abort in Sum_reduce_20"
    End If
    out0D%mean = in1D%Sum_Reduce_mean_10 ( pd1 )
    out0D%std  = in1D%Sum_Reduce_std_10  ( pd1 )
  End Procedure Sum_Reduce_10
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_20
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in2D%mean,dim=pd2), ubound(in2D%mean,dim=pd2)
       Do j = lbound(in2D%mean,dim=pd1), ubound(in2D%mean,dim=pd1)
          out = out + in2D%mean(j,i)
       End Do
    End Do
  End Procedure Sum_Reduce_mean_20
!
  Module Procedure Sum_Reduce_std_20
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in2D%mean,dim=pd2), ubound(in2D%mean,dim=pd2)
       Do j = lbound(in2D%mean,dim=pd1), ubound(in2D%mean,dim=pd1)
          out = SQRT ( in2D%std(j,i)**2 + out**2 )
       End Do
    End Do
  End Procedure Sum_Reduce_std_20
!
  Module Procedure Sum_Reduce_20
    Integer :: i, pd1, pd2
    If ( d1 .and. d2 ) Then
       pd1 = 1
       pd2 = 2
    Else
       Write (*,*) 'Both inputs need to be true'
       Error Stop "Abort in Sum_reduce_20"
    End If
    out0D%mean = in2D%Sum_Reduce_mean_20 ( pd1, pd2 )
    out0D%std  = in2D%Sum_Reduce_std_20  ( pd1, pd2 )
  End Procedure Sum_Reduce_20
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_21
    Integer :: i
    out = 0.0_rkind
    Do i = lbound(in2D%mean,dim=pd1), ubound(in2D%mean,dim=pd1)
       If ( pd1 .eq. 1 ) Then
          out = out + in2D%mean(i,id1)
       Else If ( pd1 .eq. 2 ) Then
          out = out + in2D%mean(id1,i)
       End If
    End Do
  End Procedure Sum_Reduce_mean_21
!
  Module Procedure Sum_Reduce_std_21
    Integer :: j
    out = 0.0_rkind
    Do j = lbound(in2D%mean,dim=pd1), ubound(in2D%mean,dim=pd1)
       If ( pd1 .eq. 1 ) Then
          out = SQRT ( in2D%std(j,id1)**2 + out**2 )
       Else If ( pd1 .eq. 2 ) Then
          out = SQRT ( in2D%std(id1,j)**2 + out**2 )
       End If
    End Do
  End Procedure Sum_Reduce_std_21
!
  Module Procedure Sum_Reduce_21
    Integer :: i, id1, pd1
    If      (       d1 .and. .not. d2 ) Then
       id1 = 2
       pd1 = 1
    Else If ( .not. d1 .and.       d2 ) Then
       id1 = 1
       pd1 = 2
    Else
       Write (*,*) 'Both inputs are true or false'
       Error Stop "Abort in Sum_reduce_21"
    End If
    Call out1D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in2D%mean,dim=id1)] )
    Call out1D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in2D%mean,dim=id1), ubound(in2D%mean,dim=id1)
       out1D%mean(i) = in2D%Sum_Reduce_mean_21 ( i, pd1 )
       out1D%std (i) = in2D%Sum_Reduce_std_21  ( i, pd1 )
    End Do
  End Procedure Sum_Reduce_21
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_30
    Integer :: i, j, k
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd3), ubound(in3D%mean,dim=pd3)
       Do j = lbound(in3D%mean,dim=pd2), ubound(in3D%mean,dim=pd2)
          Do k = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
             out = out + in3D%mean(k,j,i)
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_mean_30
!
  Module Procedure Sum_Reduce_std_30
    Integer :: i, j, k
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd3), ubound(in3D%mean,dim=pd3)
       Do j = lbound(in3D%mean,dim=pd2), ubound(in3D%mean,dim=pd2)
          Do k = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
             out = SQRT ( in3D%std(k,j,i)**2 + out**2 )
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_std_30
!
  Module Procedure Sum_Reduce_30
    Integer :: i, pd1, pd2, pd3
    If      ( d1  .and.  d2  .and.  d3 ) Then
       pd1 = 1
       pd2 = 2
       pd3 = 3
    Else
       Write (*,*) 'All inputs need to be true'
       Error Stop "Abort in Sum_reduce_30"
    End If
    out0D%mean = in3D%Sum_Reduce_mean_30 ( pd1, pd2, pd3 )
    out0D%std  = in3D%Sum_Reduce_std_30  ( pd1, pd2, pd3 )
  End Procedure Sum_Reduce_30
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_31
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd2), ubound(in3D%mean,dim=pd2)
       Do j = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
          If      ( pd1 .eq. 1  .and.  pd2 .eq. 2 ) Then
             out = out + in3D%mean(j,i,id1)
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3 ) Then
             out = out + in3D%mean(j,id1,i)
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3 ) Then
             out = out + in3D%mean(id1,j,i)
          End If
       End Do
    End Do
  End Procedure Sum_Reduce_mean_31
!
  Module Procedure Sum_Reduce_std_31
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd2), ubound(in3D%mean,dim=pd2)
       Do j = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
          If      ( pd1 .eq. 1  .and.  pd2 .eq. 2 ) Then
             out = SQRT ( in3D%std(j,i,id1)**2 + out**2 )
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3 ) Then
             out = SQRT ( in3D%std(j,id1,i)**2 + out**2 )
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3 ) Then
             out = SQRT ( in3D%std(id1,j,i)**2 + out**2 )
          End If
       End Do
    End Do
  End Procedure Sum_Reduce_std_31
!
  Module Procedure Sum_Reduce_31
    Integer :: i, pd1, pd2, id1
    If      (       d1  .and.        d2  .and.  .not. d3 ) Then
       pd1 = 1
       pd2 = 2
       id1 = 3
    Else If (       d1  .and.  .not. d2  .and.        d3 ) Then
       pd1 = 1
       pd2 = 3
       id1 = 2
    Else If ( .not. d1  .and.        d2  .and.        d3 ) Then
       pd1 = 2
       pd2 = 3
       id1 = 1
    Else
       Write (*,*) 'More or less than 1 of the inputs are true or false'
       Error Stop "Abort in Sum_reduce_31"
    End If
    Call out1D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in3D%mean,dim=id1)] )
    Call out1D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in3D%mean,dim=id1), ubound(in3D%mean,dim=id1)
       out1D%mean(i) = in3D%Sum_Reduce_mean_31 ( i, pd1, pd2 )
       out1D%std (i) = in3D%Sum_Reduce_std_31  ( i, pd1, pd2 )
    End Do
  End Procedure Sum_Reduce_31
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_32
    Integer :: i
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
       If      ( pd1 .eq. 1  ) Then
          out = out + in3D%mean(i,id1,id2)
      Else If ( pd1 .eq. 2 ) Then
          out = out + in3D%mean(id1,i,id2)
      Else If ( pd1 .eq. 3 ) Then
          out = out + in3D%mean(id1,id2,i)
       End If
    End Do
  End Procedure Sum_Reduce_mean_32
!
  Module Procedure Sum_Reduce_std_32
    Integer :: i
    out = 0.0_rkind
    Do i = lbound(in3D%mean,dim=pd1), ubound(in3D%mean,dim=pd1)
       If      ( pd1 .eq. 1 ) Then
          out = SQRT ( in3D%std(i,id1,id2)**2 + out**2 )
       Else If ( pd1 .eq. 2 ) Then
          out = SQRT ( in3D%std(id1,i,id2)**2 + out**2 )
       Else If ( pd1 .eq. 3 ) Then
          out = SQRT ( in3D%std(id1,id2,i)**2 + out**2 )
       End If
    End Do
  End Procedure Sum_Reduce_std_32
!
  Module Procedure Sum_Reduce_32
    Integer :: i, j, pd1, id1, id2
    If      (       d1  .and.  .not. d2  .and.  .not. d3 ) Then
       pd1 = 1
       id1 = 2
       id2 = 3
    Else If ( .not. d1  .and.        d2  .and.  .not. d3 ) Then
       pd1 = 2
       id1 = 1
       id2 = 3
    Else If ( .not. d1  .and.  .not. d2  .and.        d3 ) Then
       pd1 = 3
       id1 = 1
       id2 = 2
    Else
       Write (*,*) 'More or less than 2 of the inputs are true or false'
       Error Stop "Abort in Sum_reduce_32"
    End If
    Call out2D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in3D%mean,dim=id1),ubound(in3D%mean,dim=id2)] )
    Call out2D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in3D%mean,dim=id2), ubound(in3D%mean,dim=id2)
       Do j = lbound(in3D%mean,dim=id1), ubound(in3D%mean,dim=id1)
          out2D%mean(j,i) = in3D%Sum_Reduce_mean_32 ( j, i, pd1 )
          out2D%std (j,i) = in3D%Sum_Reduce_std_32  ( j, i, pd1 )
       End Do
    End Do
  End Procedure Sum_Reduce_32
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_40
    Integer :: i, j, k, m
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd4), ubound(in4D%mean,dim=pd4)
       Do j = lbound(in4D%mean,dim=pd3), ubound(in4D%mean,dim=pd3)
          Do k = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
             Do m = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
                out = out + in4D%mean(m,k,j,i)
             End Do
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_mean_40
!
  Module Procedure Sum_Reduce_std_40
    Integer :: i, j, k, m
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd4), ubound(in4D%mean,dim=pd4)
       Do j = lbound(in4D%mean,dim=pd3), ubound(in4D%mean,dim=pd3)
          Do k = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
             Do m = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
                out = SQRT ( in4D%std(m,k,j,i)**2 + out**2 )
             End Do
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_std_40
!
  Module Procedure Sum_Reduce_40
    Integer :: i, pd1, pd2, pd3, pd4
    If      ( d1  .and.  d2  .and.  d3  .and.  d4 ) Then
       pd1 = 1
       pd2 = 2
       pd3 = 3
       pd4 = 4
    Else
       Write (*,*) 'All inputs need to be true'
       Error Stop "Abort in Sum_reduce_41"
    End If
    out0D%mean = in4D%Sum_Reduce_mean_40 ( pd1, pd2, pd3, pd4 )
    out0D%std  = in4D%Sum_Reduce_std_40  ( pd1, pd2, pd3, pd4 )
  End Procedure Sum_Reduce_40
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_41
    Integer :: i, j, k
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd3), ubound(in4D%mean,dim=pd3)
       Do j = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
          Do k = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
             If      ( pd1 .eq. 1  .and.  pd2 .eq. 2  .and.  pd3 .eq. 3 ) Then
                out = out + in4D%mean(k,j,i,id1)
             Else If ( pd1 .eq. 1  .and.  pd2 .eq. 2  .and.  pd3 .eq. 4 ) Then
                out = out + in4D%mean(k,j,id1,i)
             Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3  .and.  pd3 .eq. 4 ) Then
                out = out + in4D%mean(k,id1,j,i)
             Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3  .and.  pd3 .eq. 4 ) Then
                out = out + in4D%mean(id1,k,j,i)
             End If
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_mean_41
!
  Module Procedure Sum_Reduce_std_41
    Integer :: i, j, k
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd3), ubound(in4D%mean,dim=pd3)
       Do j = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
          Do k = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
             If      ( pd1 .eq. 1  .and.  pd2 .eq. 2  .and.  pd3 .eq. 3 ) Then
                out = SQRT ( in4D%std(k,j,i,id1)**2 + out**2 )
             Else If ( pd1 .eq. 1  .and.  pd2 .eq. 2  .and.  pd3 .eq. 4 ) Then
                out = SQRT ( in4D%std(k,j,id1,i)**2 + out**2 )
             Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3  .and.  pd3 .eq. 4 ) Then
                out = SQRT ( in4D%std(k,id1,j,i)**2 + out**2 )
             Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3  .and.  pd3 .eq. 4 ) Then
                out = SQRT ( in4D%std(id1,k,j,i)**2 + out**2 )
             End If
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_std_41
!
  Module Procedure Sum_Reduce_41
    Integer :: i, pd1, pd2, pd3, id1
    If      (       d1  .and.        d2  .and.        d3  .and.  .not. d4 ) Then
       pd1 = 1
       pd2 = 2
       pd3 = 3
       id1 = 4
    Else If (       d1  .and.        d2  .and.  .not. d3  .and.        d4 ) Then
       pd1 = 1
       pd2 = 2
       pd3 = 4
       id1 = 3
    Else If (       d1  .and.  .not. d2  .and.        d3  .and.        d4 ) Then
       pd1 = 1
       pd2 = 3
       pd3 = 4
       id1 = 2
    Else If ( .not. d1  .and.        d2  .and.        d3  .and.        d4  ) Then
       pd1 = 2
       pd2 = 3
       pd3 = 4
       id1 = 1
    Else
       Write (*,*) 'More or less than 1 of the inputs are true or false'
       Error Stop "Abort in Sum_reduce_41"
    End If
    Call out1D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in4D%mean,dim=id1)] )
    Call out1D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in4D%mean,dim=id1), ubound(in4D%mean,dim=id1)
       out1D%mean(i) = in4D%Sum_Reduce_mean_41 ( i, pd1, pd2, pd3 )
       out1D%std (i) = in4D%Sum_Reduce_std_41  ( i, pd1, pd2, pd3 )
    End Do
  End Procedure Sum_Reduce_41
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_42
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
       Do j = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
          If      ( pd1 .eq. 1  .and.  pd2 .eq. 2 ) Then
             out = out + in4D%mean(j,i,id1,id2)
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3 ) Then
             out = out + in4D%mean(j,id1,i,id2)
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 4 ) Then
             out = out + in4D%mean(j,id1,id2,i)
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3 ) Then
             out = out + in4D%mean(id1,j,i,id2)
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 4 ) Then
             out = out + in4D%mean(id1,j,id2,i)
          Else If ( pd1 .eq. 3  .and.  pd2 .eq. 4 ) Then
             out = out + in4D%mean(id1,id2,j,i)
          End If
       End Do
    End Do
  End Procedure Sum_Reduce_mean_42
!
  Module Procedure Sum_Reduce_std_42
    Integer :: i, j
    out = 0.0_rkind
    Do i = lbound(in4D%mean,dim=pd2), ubound(in4D%mean,dim=pd2)
       Do j = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
          If      ( pd1 .eq. 1  .and.  pd2 .eq. 2 ) Then
             out = SQRT ( in4D%std(j,i,id1,id2)**2 + out**2 )
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 3 ) Then
             out = SQRT ( in4D%std(j,id1,i,id2)**2 + out**2 )
          Else If ( pd1 .eq. 1  .and.  pd2 .eq. 4 ) Then
             out = SQRT ( in4D%std(j,id1,id2,i)**2 + out**2 )
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 3 ) Then
             out = SQRT ( in4D%std(id1,j,i,id2)**2 + out**2 )
          Else If ( pd1 .eq. 2  .and.  pd2 .eq. 4 ) Then
             out = SQRT ( in4D%std(id1,j,id2,i)**2 + out**2 )
          Else If ( pd1 .eq. 3  .and.  pd2 .eq. 4 ) Then
             out = SQRT ( in4D%std(id1,id2,j,i)**2 + out**2 )
          End If
       End Do
    End Do
  End Procedure Sum_Reduce_std_42
!
  Module Procedure Sum_Reduce_42
    Integer :: i, j, pd1, pd2, id1, id2
    If      (       d1  .and.        d2  .and.  .not. d3  .and.  .not. d4 ) Then
       pd1 = 1
       pd2 = 2
       id1 = 3
       id2 = 4
    Else If (       d1  .and.  .not. d2  .and.        d3  .and.  .not. d4 ) Then
       pd1 = 1
       pd2 = 3
       id1 = 2
       id2 = 4
    Else If (       d1  .and.  .not. d2  .and.  .not. d3  .and.        d4 ) Then
       pd1 = 1
       pd2 = 4
       id1 = 2
       id2 = 3
    Else If ( .not. d1  .and.        d2  .and.        d3  .and.  .not. d4 ) Then
       pd1 = 2
       pd2 = 3
       id1 = 1
       id2 = 4
    Else If ( .not. d1  .and.        d2  .and.  .not. d3  .and.        d4 ) Then
       pd1 = 2
       pd2 = 4
       id1 = 1
       id2 = 3
    Else If ( .not. d1  .and.  .not. d2  .and.        d3  .and.        d4 ) Then
       pd1 = 3
       pd2 = 4
       id1 = 1
       id2 = 2
    Else
       Write (*,*) 'More or less than 2 of the inputs are true or false'
       Error Stop "Abort in Sum_reduce_42"
    End If
    Call out2D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in4D%mean,dim=id1),ubound(in4D%mean,dim=id2)] )
    Call out2D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in4D%mean,dim=id2), ubound(in4D%mean,dim=id2)
       Do j = lbound(in4D%mean,dim=id1), ubound(in4D%mean,dim=id1)
          out2D%mean(j,i) = in4D%Sum_Reduce_mean_42 ( j, i, pd1, pd2 )
          out2D%std (j,i) = in4D%Sum_Reduce_std_42  ( j, i, pd1, pd2 )
       End Do
    End Do
  End Procedure Sum_Reduce_42
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Sum_Reduce_mean_43
    Integer :: j
    out = 0.0_rkind
    Do j = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
       If ( pd1 .eq. 1 ) Then
          out = out + in4D%mean(j,id1,id2,id3)
       Else If ( pd1 .eq. 2 ) Then
          out = out + in4D%mean(id1,j,id2,id3)
       Else If ( pd1 .eq. 3 ) Then
          out = out + in4D%mean(id1,id2,j,id3)
       Else If ( pd1 .eq. 4 ) Then
          out = out + in4D%mean(id1,id2,id3,j)
       End If
    End Do
  End Procedure Sum_Reduce_mean_43
!
  Module Procedure Sum_Reduce_std_43
    Integer :: j
    out = 0.0_rkind
    Do j = lbound(in4D%mean,dim=pd1), ubound(in4D%mean,dim=pd1)
       If ( pd1 .eq. 1 ) Then
          out = SQRT ( in4D%std(j,id1,id2,id3)**2 + out**2 )
       Else If ( pd1 .eq. 2 ) Then
          out = SQRT ( in4D%std(id1,j,id2,id3)**2 + out**2 )
       Else If ( pd1 .eq. 3 ) Then
          out = SQRT ( in4D%std(id1,id2,j,id3)**2 + out**2 )
       Else If ( pd1 .eq. 4 ) Then
          out = SQRT ( in4D%std(id1,id2,id3,j)**2 + out**2 )
       End If
    End Do
  End Procedure Sum_Reduce_std_43
!
  Module Procedure Sum_Reduce_43
    Integer :: i, j, k, id1, id2, id3, pd1
    If      (       d1  .and.  .not. d2  .and.  .not. d3  .and.  .not. d4 ) Then
       pd1 = 1
       id1 = 2
       id2 = 3
       id3 = 4
    Else If ( .not. d1  .and.        d2  .and.  .not. d3  .and.  .not. d4 ) Then
       pd1 = 2
       id1 = 1
       id2 = 3
       id3 = 4
    Else If ( .not. d1  .and.  .not. d2  .and.        d3  .and.  .not. d4 ) Then
       pd1 = 3
       id1 = 1
       id2 = 2
       id3 = 4
    Else If ( .not. d1  .and.  .not. d2  .and.  .not. d3  .and.        d4 ) Then
       pd1 = 4
       id1 = 1
       id2 = 2
       id3 = 3
    Else
       Write (*,*) 'More or less than 1 of the inputs are true or false'
       Error Stop "Abort in Sum_reduce_43"
    End If
    Call out3D%set_mean ( constant=0.0_rkind, mean_shape=[ubound(in4D%mean,dim=id1),ubound(in4D%mean,dim=id2),ubound(in4D%mean,dim=id3)] )
    Call out3D%set_std  ( constant=0.0_rkind )
    Do i = lbound(in4D%mean,dim=id3), ubound(in4D%mean,dim=id3)
       Do j = lbound(in4D%mean,dim=id2), ubound(in4D%mean,dim=id2)
          Do k = lbound(in4D%mean,dim=id1), ubound(in4D%mean,dim=id1)
             out3D%mean(k,j,i) = in4D%Sum_Reduce_mean_43 ( k, j, i, pd1 )
             out3D%std (k,j,i) = in4D%Sum_Reduce_std_43  ( k, j, i, pd1 )
          End Do
       End Do
    End Do
  End Procedure Sum_Reduce_43
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule statistical_math_add_smod

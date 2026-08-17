Submodule (statistical_math_data_mod) statistical_math_accessors_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 0D real Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_mean_0
    this%mean = constant
  End Procedure set_mean_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_std_0
    this%std = constant
  End Procedure set_std_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_mean_0
     m = this%mean
  End Procedure get_mean_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_std_0
     s = this%std
  End Procedure get_std_0
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_0D_to_1D
     Call out1D%set_mean ( constant=this%mean, mean_mold=mold1D )
     Call out1D%set_std  ( constant=this%std )
  End Procedure Convert_0D_to_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_0D_to_2D
     Call out2D%set_mean ( constant=this%mean, mean_mold=mold2D )
     Call out2D%set_std  ( constant=this%std )
  End Procedure Convert_0D_to_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_0D_to_3D
     Call out3D%set_mean ( constant=this%mean, mean_mold=mold3D )
     Call out3D%set_std  ( constant=this%std )
  End Procedure Convert_0D_to_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_0D_to_4D
     Call out4D%set_mean ( constant=this%mean, mean_mold=mold4D )
     Call out4D%set_std  ( constant=this%std )
  End Procedure Convert_0D_to_4D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 1D real data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_mean_1
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_constant_mean_1: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_constant_mean_1: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_constant_mean_1: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If ( Allocated(this%mean) ) Deallocate(this%mean)
     Allocate ( this%mean(d(1)), source=constant)
!
  End Procedure set_constant_mean_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_std_1
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_constant_std_1: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_constant_std_1: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_constant_std_1: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If ( Allocated(this%std) ) Deallocate(this%std)
     Allocate( this%std(d(1)), source=constant)
!
  End Procedure set_constant_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_mean_1
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_array_mean_1: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_array_mean_1: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_array_mean_1: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If ( Allocated(this%mean) ) Deallocate(this%mean)
     Allocate( this%mean(d(1)), source=array)
!
  End Procedure set_array_mean_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_std_1
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_array_std_1: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_array_std_1: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_array_std_1: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If ( Allocated(this%std) ) Deallocate(this%std)
     Allocate( this%std(d(1)), source=array)
!
  End Procedure set_array_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_elemental_mean_1
     this%mean(d1) = mean
  End Procedure set_elemental_mean_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_elemental_std_1
     If ( Present(mean) ) Then
        this%std(d1) = rel_err * mean
     Else
        this%std(d1) = rel_err
     End If
  End Procedure set_elemental_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_mean_1
     If ( Allocated(m) ) Deallocate ( m )
     Allocate ( m, mold=this%mean )
     m = this%mean
  End Procedure get_array_mean_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_std_1
     If ( Allocated(s) ) Deallocate ( s )
     Allocate ( s, mold=this%std )
     s = this%std
  End Procedure get_array_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_mean_1
     m = this%mean(d1)
  End Procedure get_elemental_mean_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_std_1
     s = this%std(d1)
  End Procedure get_elemental_std_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_1D_to_2D
!
     Integer(KIND=ikind) :: i
     Integer, Dimension(1) :: ithis
     Integer, Dimension(2) :: iout2D
!
     Call out2D%set_mean ( constant=0.0_rkind, mean_mold=mold2D )
     Call out2D%set_std  ( constant=0.0_rkind )
!
     iout2D = Shape ( mold2D%mean )
     ithis = Shape ( this%mean )
!
     If ( ithis(1) .eq. iout2D(1) ) Then
        Do i = lbound(mold2D%mean,dim=2), ubound(mold2D%mean,dim=2)
           out2D%mean(:,i) = this%mean(:)
           out2D%std (:,i) = this%std (:)
        End Do
     Else If ( ithis(1) .eq. iout2D(2) ) Then
        Do i = lbound(mold2D%mean,dim=1), ubound(mold2D%mean,dim=1)
           out2D%mean(i,:) = this%mean(:)
           out2D%std (i,:) = this%std (:)
        End Do
     Else
        Error Stop "Array Sizes do not match - Program abort in Convert_1D_to_2D"
     End If
!
  End Procedure Convert_1D_to_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 2D real data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_mean_2
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_constant_mean_2: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_constant_mean_2: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_constant_mean_2: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2)), source=constant)
!
  End Procedure set_constant_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_std_2
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_constant_std_2: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_constant_std_2: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_constant_std_2: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2)), source=constant)
!
  End Procedure set_constant_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_mean_2
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_array_mean_2: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_array_mean_2: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_array_mean_2: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2)), source=array)
!
  End Procedure set_array_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_std_2
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_array_std_2: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_array_std_2: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_array_std_2: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2)), source=array)
!
  End Procedure set_array_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_elemental_mean_2
     this%mean(d1,d2) = mean
  End Procedure set_elemental_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_elemental_std_2
     If ( Present(mean) ) Then
        this%std(d1,d2) = rel_err * mean
     Else
        this%std(d1,d2) = rel_err
     End If
  End Procedure set_elemental_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_column_mean_2
     If ( l1 .and.  .not. l2 ) Then
        this%mean(:,d) = mean(:)
     Else If ( .not. l1  .and.  l2 ) Then
        this%mean(d,:) = mean(:)
     Else
        Error Stop "l1 and l2 are the same in set_column_mean_2 - Abort"
     End If
  End Procedure set_column_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_column_std_2
     If ( Present(mean) ) Then
        If ( l1  .and.  .not. l2 ) Then
           this%std(:,d) = rel_err(:) * mean(:)
        Else If ( .not. l1  .and.  l2 ) Then
           this%mean(d,:) = rel_err(:) * mean(:)
        Else
           Error Stop "l1 and l2 are the same in set_column_std_2 - Abort"
        End If
     Else
        If ( l1  .and.  .not. l2 ) Then
           this%std(:,d) = rel_err(:)
        Else If ( .not. l1  .and.  l2 ) Then
           this%mean(d,:) = rel_err(:)
        Else
           Error Stop "l1 and l2 are the same in set_column_std_2 - Abort"
        End If
     End If
  End Procedure set_column_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_mean_2
     If ( Allocated(m) ) Deallocate ( m )
     Allocate ( m, mold=this%mean )
     m = this%mean
  End Procedure get_array_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_std_2
     If ( Allocated(s) ) Deallocate ( s )
     Allocate ( s, mold=this%std )
     s = this%std
  End Procedure get_array_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_mean_2
     m = this%mean(d1,d2)
  End Procedure get_elemental_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_std_2
     s = this%std(d1,d2)
  End Procedure get_elemental_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_column_mean_2
     If ( l1  .and.  .not. l2 ) Then
        If ( Allocated(m) ) Deallocate ( m )
        Allocate ( m ( lbound(this%mean,dim=1):ubound(this%mean,dim=1) ) )
        m(:) = this%mean(:,d)
     Else If ( .not. l1  .and.  l2 ) Then
        If ( Allocated(m) ) Deallocate ( m )
        Allocate ( m ( lbound(this%mean,dim=2):ubound(this%mean,dim=2) ) )
        m(:) = this%mean(d,:)
     Else
        Error Stop "l1 and l2 are the same in get_column_mean_2 - Abort"
     End If
  End Procedure get_column_mean_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_column_std_2
     If ( l1  .and.  .not. l2 ) Then
        If ( Allocated(s) ) Deallocate ( s )
        Allocate ( s ( lbound(this%std,dim=1):ubound(this%std,dim=1) ) )
        s(:) = this%std(:,d)
     Else If ( .not. l1  .and.  l2 ) Then
        If ( Allocated(s) ) Deallocate ( s )
        Allocate ( s ( lbound(this%std,dim=2):ubound(this%std,dim=2) ) )
        s(:) = this%std(d,:)
     Else
        Error Stop "l1 and l2 are the same in get_column_std_2 - Abort"
     End If
  End Procedure get_column_std_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_2D_to_4D
!
     Integer(KIND=ikind) :: i, j
     Integer, Dimension(2) :: ithis
     Integer, Dimension(4) :: iout4D
!
     Call out4D%set_mean ( constant=0.0_rkind, mean_mold=mold4D )
     Call out4D%set_std  ( constant=0.0_rkind )
!
     iout4D = Shape ( mold4D%mean )
     ithis  = Shape ( this%mean )
!
     If      ( ithis(1) .eq. iout4D(1)  .and.  ithis(2) .eq. iout4D(2) ) Then
        Do i = lbound(mold4D%mean,dim=4), ubound(mold4D%mean,dim=4)
           Do j = lbound(mold4D%mean,dim=3), ubound(mold4D%mean,dim=3)
              out4D%mean(:,:,j,i) = this%mean(:,:)
              out4D%std (:,:,j,i) = this%std (:,:)
           End Do
        End Do
     Else If ( ithis(1) .eq. iout4D(1)  .and.  ithis(2) .eq. iout4D(3) ) Then
        Do i = lbound(mold4D%mean,dim=4), ubound(mold4D%mean,dim=4)
           Do j = lbound(mold4D%mean,dim=2), ubound(mold4D%mean,dim=2)
              out4D%mean(:,j,:,i) = this%mean(:,:)
              out4D%std (:,j,:,i) = this%std (:,:)
           End Do
        End Do
     Else If ( ithis(1) .eq. iout4D(1)  .and.  ithis(2) .eq. iout4D(4) ) Then
        Do i = lbound(mold4D%mean,dim=3), ubound(mold4D%mean,dim=3)
           Do j = lbound(mold4D%mean,dim=2), ubound(mold4D%mean,dim=2)
              out4D%mean(:,j,i,:) = this%mean(:,:)
              out4D%std (:,j,i,:) = this%std (:,:)
           End Do
        End Do
     Else If ( ithis(1) .eq. iout4D(2)  .and.  ithis(2) .eq. iout4D(3) ) Then
        Do i = lbound(mold4D%mean,dim=4), ubound(mold4D%mean,dim=4)
           Do j = lbound(mold4D%mean,dim=1), ubound(mold4D%mean,dim=1)
              out4D%mean(i,:,:,j) = this%mean(:,:)
              out4D%std (i,:,:,j) = this%std (:,:)
           End Do
        End Do
     Else If ( ithis(1) .eq. iout4D(2)  .and.  ithis(2) .eq. iout4D(4) ) Then
        Do i = lbound(mold4D%mean,dim=3), ubound(mold4D%mean,dim=3)
           Do j = lbound(mold4D%mean,dim=1), ubound(mold4D%mean,dim=1)
              out4D%mean(j,:,i,:) = this%mean(:,:)
              out4D%std (j,:,i,:) = this%std (:,:)
           End Do
        End Do
     Else If ( ithis(1) .eq. iout4D(3)  .and.  ithis(2) .eq. iout4D(4) ) Then
        Do i = lbound(mold4D%mean,dim=2), ubound(mold4D%mean,dim=2)
           Do j = lbound(mold4D%mean,dim=1), ubound(mold4D%mean,dim=1)
              out4D%mean(j,i,:,:) = this%mean(:,:)
              out4D%std (j,i,:,:) = this%std (:,:)
           End Do
        End Do
     Else
        Error Stop "Array Sizes do not match - Program abort in Convert_2D_to_4D"
     End If
!
  End Procedure Convert_2D_to_4D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 3D real data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_mean_3
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_constant_mean_3: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_constant_mean_3: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_constant_mean_3: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2),d(3)), source=constant)
!
  End Procedure set_constant_mean_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_std_3
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_constant_std_3: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_constant_std_3: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_constant_std_3: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2),d(3)), source=constant)
!
  End Procedure set_constant_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_mean_3
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_array_mean_3: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_array_mean_3: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_array_mean_3: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2),d(3)), source=array)
!
  End Procedure set_array_mean_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_std_3
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_array_std_3: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_array_std_3: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_array_std_3: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2),d(3)), source=array)
!
  End Procedure set_array_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_mean_4
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_constant_mean_4: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_constant_mean_4: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_constant_mean_4: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2),d(3),d(4)), source=constant)
!
  End Procedure set_constant_mean_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_constant_std_4
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_constant_std_4: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_constant_std_4: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_constant_std_4: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2),d(3),d(4)), source=constant)
!
  End Procedure set_constant_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_mean_3
     If ( Allocated(m) ) Deallocate ( m )
     Allocate ( m, mold=this%mean )
     m = this%mean
  End Procedure get_array_mean_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_std_3
     If ( Allocated(s) ) Deallocate ( s )
     Allocate ( s, mold=this%std )
     s = this%std
  End Procedure get_array_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_mean_3
     m = this%mean(d1,d2,d3)
  End Procedure get_elemental_mean_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_std_3
     s = this%std(d1,d2,d3)
  End Procedure get_elemental_std_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 4D real data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_mean_4
!
     Integer, Parameter :: num_dims=Size(Shape(this%mean))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(mean_mold) .and. Present(mean_shape) ) Then
        Error Stop "Set_array_mean_4: ambiguous shape"
     Else If ( Present(mean_mold) ) Then
        d = Shape(mean_mold%mean)
     Else If ( Present(mean_shape) ) Then
        If (Size(mean_shape) .ne. num_dims) Error Stop "Set_array_mean_4: invalid shape"
        d = mean_shape
     Else If (Allocated(this%std)) Then
        d = Shape(this%std)
     Else
        Error Stop "Set_array_mean_4: either mean_mold or mean_shape must be present or std must be previously allocated"
     End If
!
     If (Allocated(this%mean)) Deallocate(this%mean)
     Allocate( this%mean(d(1),d(2),d(3),d(4)), source=array)
!
  End Procedure set_array_mean_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_array_std_4
!
     Integer, Parameter :: num_dims=Size(Shape(this%std))
     Integer, Dimension(num_dims) :: d
!
     If ( Present(std_mold) .and. Present(std_shape) ) Then
        Error Stop "Set_array_std_4: ambiguous shape"
     Else If ( Present(std_mold) ) Then
        d = Shape(std_mold%std)
     Else If ( Present(std_shape) ) Then
        If (Size(std_shape) .ne. num_dims) Error Stop "Set_array_std_4: invalid shape"
        d = std_shape
     Else If (Allocated(this%mean)) Then
        d = Shape(this%mean)
     Else
        Error Stop "Set_array_std_4: either std_mold or std_shape must be present or mean must be previously allocated"
     End If
!
     If (Allocated(this%std)) Deallocate(this%std)
     Allocate( this%std(d(1),d(2),d(3),d(4)), source=array)
!
  End Procedure set_array_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_mean_4
     If ( Allocated(m) ) Deallocate ( m )
     Allocate ( m, mold=this%mean )
     m = this%mean
  End Procedure get_array_mean_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_array_std_4
     If ( Allocated(s) ) Deallocate ( s )
     Allocate ( s, mold=this%std )
     s = this%std
  End Procedure get_array_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_mean_4
     m = this%mean(d1,d2,d3,d4)
  End Procedure get_elemental_mean_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_elemental_std_4
     s = this%std(d1,d2,d3,d4)
  End Procedure get_elemental_std_4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule statistical_math_accessors_smod

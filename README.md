# Description

This project overloads the 4 mathmetical array operators (`+`, `-`, `*`, and `/`) to allow statistical mathematics for real (rkind) variables.  What this means is:

- `a+/-e + b+/-f = a+b +/- sqrt ( e^2 + f^2 )`
- `a+/-e - b+/-f = a-b +/- sqrt ( e^2 + f^2 )`
- `a+/-e * b+/-f = a*b +/- a*b * sqrt ( (e/a)^2 + f/b)^2 ) if a and b <> 0.0`
- `a+/-e / b+/-f = a/b +/- a/b * sqrt ( (e/a)^2 + f/b)^2 ) if a and b <> 0.0`

where `a` and `b` are the mean values over an interval and `e` and `f` are the standard deviation or error values of each mean.  Currently, it is assumed that the error is symetric around the mean and the error is in the range of `a` and `b` only.  No domain errors can be used.

This will work for 0D (or scalars), 1D, 2D, 3D, and 4D arrays (NOT MATRICES).  Mixing and matching of dimensions is allowed in a few circumstances and will be noted. The pair of values are labeled `mean` and `std`.  These are private data and must be set and used via accessors: `set_` and `get_`.  There are two ways to set the values.  You can set all the values to a constant or pass in the scalar or array of values you'd like to set them to.  Because of the nature of Fortran, the `get_` accessors are not functions.  This gaurentees that the output array has the proper dimension bounds needed for the work being done.

Of course, same dimensional arrays can always be used.  However,
- 1D and 0D arrays can be used
- 2D and 1D arrays can be used
- 2D and 0D arrays can be used
- 3D and 0D arrays can be used
- 4D and 2D arrays can be used
- 4D and 0D arrays can be used

There is also a sum_reduce capability.  An array can be reduced by summation from nD to (n-1)D, or (n-2)D, or ..., or 0D.  What ranks are collasped are controlled by a mask.

# Objects Created

Objects created:
- Statistical_Math_Data_0
- Statistical_Math_Data_1 
- Statistical_Math_Data_2
- Statistical_Math_Data_3
- Statistical_Math_Data_4

Public functions:

0. Scalars
   - none
1. 1D Array
   - Sum_Reduce_10 ( d1 )
      * d1     - logical: set to `.true.` if that rank is to be summed (for 1D, error if not set to true)
      * Result - rkind: The summation of the required ranks
2. 2D Array
   - Sum_Reduce_21 ( d1, d2 )
      * d1     - logical: set to `.true.` if the first rank is to be summed (if `d2=.true`, then `d1=.false.`)
      * d2     - logical: set to `.true.` if the second rank is to be summed (if `d1=.true`, then `d2=.false.`)
      * Result - rkind, alloc, dimen(:): The summation of the required ranks
   - Sum_Reduce_20 ( d1, d2 )
      * d1     - logical: must be set to `.true.`
      * d2     - logical: must be set to `.true.`
      * Result - rkind: The summation of the required ranks
3. 3D Array
   - Sum_Reduce_32 ( d1, d2, d3 )
      * d1     - logical: set to `.true.` if the first rank is to be summed ( if `d2=d3=.true.`, then `d1=.false.` )
      * d2     - logical: set to `.true.` if the second rank is to be summed ( if `d1=d3=.true.`, then `d2=.false.` )
      * d3     - logical: set to `.true.` if the third rank is to be summed ( if `d1=d2=.true.`, then `d3=.false.` )
      * Result - rkind, alloc, dimen(:,:): The summation of the required ranks
   - Sum_Reduce_31 ( d1, d2, d3 )
      * d1     - logical: set to `.true.` if the first rank is to be summed (only 1 value can be set to `.true.`)
      * d2     - logical: set to `.true.` if the second rank is to be summed (only 1 value can be set to `.true.`)
      * d3     - logical: set to `.true.` if the thrid rank is to be summed (only 1 value can be set to `.true.`)
      * Result - rkind, alloc, dimen(:): The summation of the required ranks
   - Sum_Reduce_30 ( d1, d2, d3 )
      * d1     - logical: must be set to `.true.`
      * d2     - logical: must be set to `.true.`
      * d3     - logical: must be set to `.true.`
      * Result - rkind: The summation of the required ranks
4. 4D Array
   - Sum_Reduce_43 ( d1, d2, d3, d4 )
      * d1     - logical: set to `.true.` if the first rank is to be summed ( if `d2=d3=d4=.true.`, then `d1=.false.` )
      * d2     - logical: set to `.true.` if the second rank is to be summed ( if `d1=d3=d4=.true.`, then `d2=.false.` )
      * d3     - logical: set to `.true.` if the third rank is to be summed ( if `d1=d2=d4=.true.`, then `d3=.false.` )
      * d4     - logical: set to `.true.` if the fourth rank is to be summed ( if `d1=d2=d3=.true.`, then `d4=.false.` )
      * Result - rkind, alloc, dimen(:,:,:): The summation of the required ranks
   - Sum_Reduce_42 ( d1, d2, d3, d4 )
      * d1     - logical: set to `.true.` if the first rank is to be summed ( only 2 values can be set to `.true.` )
      * d2     - logical: set to `.true.` if the second rank is to be summed ( only 2 values can be set to `.true.` )
      * d3     - logical: set to `.true.` if the third rank is to be summed ( only 2 values can be set to `.true.` )
      * d4     - logical: set to `.true.` if the fourth rank is to be summed ( only 2 values can be set to `.true.` )
      * Result - rkind, alloc, dimen(:,:): The summation of the required ranks
   - Sum_Reduce_41 ( d1, d2, d3, d4 )
      * d1     - logical: set to `.true.` if the first rank is to be summed (only 1 value can be set to `.true.`)
      * d2     - logical: set to `.true.` if the second rank is to be summed (only 1 value can be set to `.true.`)
      * d3     - logical: set to `.true.` if the thrid rank is to be summed (only 1 value can be set to `.true.`)
      * d4     - logical: set to `.true.` if the fourth rank is to be summed (only 1 value can be set to `.true.`)
      * Result - rkind, alloc, dimen(:): The summation of the required ranks
   - Sum_Reduce_40 ( d1, d2, d3, d4 )
      * d1     - logical: must be set to `.true.`
      * d2     - logical: must be set to `.true.`
      * d3     - logical: must be set to `.true.`
      * d4     - logical: must be set to `.true.`
      * Result - rkind: The summation of the required ranks

Public subroutines:

NOTES:
- `mean_shape` and `mean_mold` are mutually exclusive and this is checked.
- once the `mean` or the `std` is shaped or molded, the other is shaped the same way and just a value needs to be `set_`. Mis-matches are not checked.

0. Scalars
   - set_Mean ( constant )
      * constant - rkind: the mean value of the statistical number for scalars only.
   - set_STD ( constant )
      * constant - rkind: the standard devistion value of the statistical number
   - get_Mean ( m )
      * m - rkind: the mean value
   - get_STD ( s )
      * s - rkind: the standard deviation value
1. 1D Array
   - set_Mean ( constant, mean_shape=, mean_mold= )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 1 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( constant, std_shape=, std_mold=  )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 1 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - set_Mean ( array, mean_shape=, mean_mold= )
      * array      - rkind, dimen(:): a 1D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 1 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( array, std_shape=, std_mold=  )
      * array      - rkind, dimen(:): a 1D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 1 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - get_Mean ( m )
      * m - rkind, alloc, dimen(:): the mean values
   - get_STD  ( s )
      * s - rkind, alloc, dimen(:): the standard deviation values
   - get_Mean ( d1, m )
      * d1 - ikind: the element wanted
      * m  - rkind: the mean value
   - get_STD  ( d1, s )
      * d1 - ikind: the element wanted
      * s  - rkind: the stanbdard deviation value
2. 2D Array
   - set_Mean ( constant, mean_shape=, mean_mold= )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 2 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( constant, std_shape=, std_mold=  )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 2 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - set_Mean ( array, mean_shape=, mean_mold= )
      * array      - rkind, dimen(:,:): a 2D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 2 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( array, std_shape=, std_mold=  )
      * array      - rkind, dimen(:,:): a 2D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 2 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - set_Mean ( d1, d2, m )
      * d1 - ikind: the value of the first dimension
      * d2 - ikind: the value of the second dimension
      * m  - rkind: the mean to fill the data
   - set_STD  ( d1, d2, s )
      * d1 - ikind: the value of the first dimension
      * d2 - ikind: the value of the second dimension
      * s  - rkind: the standard deviation to fill the data
   - set_Mean ( l1, l2, d, m )
      * l1 - logical: if true, fill the first dimension with the data
      * l2 - logical: if true, fill the second dimension with the data
      * d  - ikind: the element of whatever dimension is false
      * m  - rkind: the mean to fill the data
   - set_STD  ( l1, l2, d, s )
      * l1 - logical: if true, fill the first dimension with the data
      * l2 - logical: if true, fill the second dimension with the data
      * d  - ikind: the element of whatever dimension is false
      * s  - rkind: the standard deviation to fill the data
   - get_Mean ( m )
      * m - rkind, alloc, dimen(:,:): the mean values
   - get_STD  ( s )
      * s - rkind, alloc, dimen(:,:): the standard deviation values
   - get_Mean ( d1, d2, m )
      * d1 - ikind: the element wanted for the first dimension
      * d2 - ikind: the element wanted for the second dimension
      * m  - rkind: the mean value
   - get_STD  ( d1, d2, s )
      * d1 - ikind: the element wanted for the first dimension
      * d2 - ikind: the element wanted for the second dimension
      * s  - rkind: the stanbdard deviation value
   - get_Mean ( l1, l2, d, m )
      * l1 - logical: if true, fill the first dimension with the data
      * l2 - logical: if true, fill the second dimension with the data
      * d  - ikind: the element of whatever dimension is false
      * m  - rkind, alloc, dimen(:): the mean value
   - get_STD  ( l1, l2, d, s )
      * l1 - logical: if true, fill the first dimension with the data
      * l2 - logical: if true, fill the second dimension with the data
      * d  - ikind: the element of whatever dimension is false
      * s  - rkind: the standard deviation value
3. 3D Array
   - set_Mean ( constant, mean_shape=, mean_mold= )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 3 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( constant, std_shape=, std_mold=  )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 3 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - set_Mean ( array, mean_shape=, mean_mold= )
      * array      - rkind, dimen(:,:,:): a 3D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 3 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( array, std_shape=, std_mold=  )
      * array      - rkind, dimen(:,:,:): a 3D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 3 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - get_Mean ( m )
      * m  - rkind, alloc, dimen(:): the mean values
   - get_STD  ( s )
      * s  - rkind, alloc, dimen(:): the standard deviation values
   - get_Mean ( d1, d2, d3, m )
      * d1 - ikind: first dimension index
      * d2 - ikind: second dimension index
      * d3 - ikind: third dimension index
      * m  - rkind: the mean value
   - get_STD  ( d1, d2, d3, s )
      * d1 - ikind: first dimension index
      * d2 - ikind: second dimension index
      * d3 - ikind: third dimension index
      * s  - rkind: the standard deviation value
4. 4D Array
   - set_Mean ( constant, mean_shape=, mean_mold= )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 4 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( constant, std_shape=, std_mold=  )
      * constant   - rkind: a constant used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 4 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - set_Mean ( array, mean_shape=, mean_mold= )
      * array      - rkind, dimen(:,:,:,:): a 4D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 4 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `mean` can be used to size the array
   - set_STD  ( array, std_shape=, std_mold=  )
      * array      - rkind, dimen(:,:,:,:): a 4D array used to fill the data
      * mean_shape - ikind, dimen(:): Optional: an integer 1D array with a size of 4 set to the number of elements of the array
      * mean_mold  - (Statistical_math_1), Optional: another `std` can be used to size the array
   - get_Mean ( m )
      * m  - rkind, alloc, dimen(:): the mean values
   - get_STD  ( s )
      * s  - rkind, alloc, dimen(:): the standard deviation values
   - get_Mean ( d1, d2, d3, d4, m )
      * d1 - ikind: first dimension index
      * d2 - ikind: second dimension index
      * d3 - ikind: third dimension index
      * d4 - ikind: fourth dimension index
      * m  - rkind: the mean value
   - get_STD  ( d1, d2, d3, d4, s )
      * d1 - ikind: first dimension index
      * d2 - ikind: second dimension index
      * d3 - ikind: third dimension index
      * d4 - ikind: fourth dimension index
      * s  - rkind: the standard deviation value

Public data:
- none

Public overloaded operators:
- `+` - addition
- `-` - substraction
- `*` - multiplication
- `\` - division

# Use

```fortran
Use kind_parameters_mod
Use statistical_math_data_mod
!
Integer(KIND=ikind), Dimension(3)               :: shape_3 = [ 3, 5, 2 ]
Real(KIND=ikind), Allocatable, Dimension(:,:,:) :: m, s
Type ( Statistical_Math_Data_3 )                :: a, b, c
!
Call a%set_mean ( constant=4.0_rkind, mean_shape=shape_3 )
Call a%set_std  ( constant=0.5_rkind )
!
Call b%set_std  ( constant=0.2_rkind, mean_mold=a )
Call b%set_mean ( constant=5.0_rkind )
!
c = a + b
!
Call c%get_mean ( m )     ! all m values are        4.0   + 5.0     = 9.0
Call c%get_std  ( s )     ! all s values are SQRT ( 0.5^2 + 0.2^2 ) = 0.538516481
```

# Called Objects

- kind_parameters_mod

# Testing

Lots of testing is needed as Intel has some problems with 1D and scalars with these overloaded operators.  This is for oneAPI 2024 and 2025.  The test program to compile and execute is chosen based on the compiler being used.  It appears that the gcc 15 and flang 21 compilers work fine.

# Left to do

1. testing with the Intel compiler to make work.

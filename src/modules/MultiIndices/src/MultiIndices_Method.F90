! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Methods of `MultiIndices_`, the multi-indices of a simplex
!
! A multi-index of a simplex of dimension `d` has `d + 1` non-negative
! integers.
! The integers of one multi-index add up to the order `n`.
! The methods count the multi-indices and list them.

MODULE MultiIndices_Method
USE BaseType, ONLY: MultiIndices_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: Initiate
PUBLIC :: MultiIndices
PUBLIC :: DEALLOCATE
PUBLIC :: Display
PUBLIC :: Size
PUBLIC :: GetMultiIndices

!----------------------------------------------------------------------------
!                                                          Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Initiate the multi-indices from the order and the dimension
!
! Sets the order `n` and the dimension `d` of `obj`.
! It does not check the values.
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/Initiate_test_1.F90)
!
! See also: [[obj_MultiIndices]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate1(obj, n, d)
    TYPE(MultiIndices_), INTENT(INOUT) :: obj
    !! the multi-indices
    INTEGER(I4B), INTENT(IN) :: n
    !! order
    INTEGER(I4B), INTENT(IN) :: d
    !! dimension of the simplex
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       MultiIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Construct the multi-indices from the order and the dimension
!
! Returns a `MultiIndices_` object with order `n` and dimension `d`.
! It does not check the values.
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/MultiIndices_test_1.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE MultiIndices
  MODULE PURE FUNCTION obj_MultiIndices(n, d) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order
    INTEGER(I4B), INTENT(IN) :: d
    !! dimension of the simplex
    TYPE(MultiIndices_) :: ans
    !! the multi-indices
  END FUNCTION obj_MultiIndices
END INTERFACE MultiIndices

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Reset the multi-indices
!
! Sets the order `n` and the dimension `d` of `obj` to zero.
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/Deallocate_test_1.F90)

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(MultiIndices_), INTENT(INOUT) :: obj
    !! the multi-indices
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Display the order and the dimension
!
! Prints `msg`, then the order `n` and the dimension `d` of `obj`.
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/Display_test_1.F90)

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    TYPE(MultiIndices_), INTENT(IN) :: obj
    !! the multi-indices
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the values
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! output unit, optional
  END SUBROUTINE obj_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                           Size@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Get the number of multi-indices of order `n`
!
! Returns the number of multi-indices whose entries add up to `n`.
!
! Formula:
!   $$ ans = \binom{n + d}{d} $$
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/Size_test_1.F90)
! - [test 3](|base|MultiIndices/examples/Size_test_3.F90)
!   with high orders
!
! See also: [[obj_Size2]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size1(obj) RESULT(ans)
    TYPE(MultiIndices_), INTENT(IN) :: obj
    !! the multi-indices
    INTEGER(I4B) :: ans
    !! number of multi-indices
  END FUNCTION obj_Size1
END INTERFACE Size

!----------------------------------------------------------------------------
!                                                           Size@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Get the number of multi-indices of order `n` or lower
!
! If `upto` is true, it counts the multi-indices of all orders
! from 0 to `n`.
! If `upto` is false, it returns the same value as `Size(obj)`.
!
! Examples
!
! - [test 2](|base|MultiIndices/examples/Size_test_2.F90)
! - [test 3](|base|MultiIndices/examples/Size_test_3.F90)
!   with high orders
!
! See also: [[obj_Size1]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size2(obj, upto) RESULT(ans)
    TYPE(MultiIndices_), INTENT(IN) :: obj
    !! the multi-indices
    LOGICAL(LGT), INTENT(IN) :: upto
    !! if true, count the orders 0 to `n`; if false, count order `n`
    INTEGER(I4B) :: ans
    !! number of multi-indices
  END FUNCTION obj_Size2
END INTERFACE Size

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Get the multi-indices of order `n`
!
! Returns all multi-indices whose entries add up to `n`.
! Each column of `ans` is one multi-index.
!
! Examples
!
! - [test 1](|base|MultiIndices/examples/GetMultiIndices_test_1.F90)
!
! See also: [[obj_GetMultiIndices2]], [[obj_Size1]]

INTERFACE GetMultiIndices
  MODULE PURE FUNCTION obj_GetMultiIndices1(obj) RESULT(ans)
    TYPE(MultiIndices_), INTENT(IN) :: obj
    !! the multi-indices
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! multi-indices, size is `d + 1` rows and `Size(obj)` columns
  END FUNCTION obj_GetMultiIndices1
END INTERFACE GetMultiIndices

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Get the multi-indices of order `n` or lower
!
! If `upto` is true, it returns the multi-indices of all orders
! from 0 to `n`.
! Each column of `ans` is one multi-index.
! The columns go from the lowest order to the highest.
!
! If `upto` is false, it returns the same value as
! `GetMultiIndices(obj)`.
!
! Examples
!
! - [test 2](|base|MultiIndices/examples/GetMultiIndices_test_2.F90)
!
! See also: [[obj_GetMultiIndices1]], [[obj_Size2]]

INTERFACE GetMultiIndices
  MODULE PURE FUNCTION obj_GetMultiIndices2(obj, upto) RESULT(ans)
    TYPE(MultiIndices_), INTENT(IN) :: obj
    !! the multi-indices
    LOGICAL(LGT), INTENT(IN) :: upto
    !! if true, return the orders 0 to `n`; if false, only order `n`
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! multi-indices, size is `d + 1` rows and `Size(obj, upto)` columns
  END FUNCTION obj_GetMultiIndices2
END INTERFACE GetMultiIndices

END MODULE MultiIndices_Method

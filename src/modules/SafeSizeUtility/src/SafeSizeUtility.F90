! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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
! date: 2024-04-08
! summary: Size of an allocatable vector that may not be allocated.
!
! This module provides the generic function `SafeSize`.
! It works like the intrinsic `SIZE` for an allocatable vector.
! It returns 0 when the vector is not allocated, instead of failing.
!
! `SafeSize` accepts allocatable vectors of these types:
!
! - integers: `INT8`, `INT16`, `INT32`, `INT64`
! - reals: `REAL32`, `REAL64`
! - logicals: `LGT`

MODULE SafeSizeUtility
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE

PUBLIC :: SafeSize

!----------------------------------------------------------------------------
!                                                                 SafeSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Size of an allocatable integer vector, or 0 if not allocated.
!
! Returns the size of an allocatable integer vector.
! If `VALUE` is not allocated, it returns 0.
!
! It accepts the kinds `INT8`, `INT16`, `INT32` and `INT64`.
! An allocated vector of size 0 also gives 0.
!
! Returns:
!   ans : INTEGER(I4B) - `SIZE(VALUE)` if allocated, otherwise 0
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{SIZE}(\mathrm{VALUE}), & \text{if VALUE is allocated} \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|SafeSizeUtility/examples/SafeSize_test_1.F90)
! - [test 4](|base|SafeSizeUtility/examples/SafeSize_test_4.F90)

INTERFACE SafeSize
  MODULE PURE FUNCTION SafeSize1(VALUE) RESULT(ans)
    INTEGER(INT8), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize1

  MODULE PURE FUNCTION SafeSize2(VALUE) RESULT(ans)
    INTEGER(INT16), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize2

  MODULE PURE FUNCTION SafeSize3(VALUE) RESULT(ans)
    INTEGER(INT32), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize3

  MODULE PURE FUNCTION SafeSize6(VALUE) RESULT(ans)
    INTEGER(INT64), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize6
END INTERFACE SafeSize

!----------------------------------------------------------------------------
!                                                                 SafeSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Size of an allocatable real vector, or 0 if not allocated.
!
! Returns the size of an allocatable real vector.
! If `VALUE` is not allocated, it returns 0.
!
! It accepts the kinds `REAL32` and `REAL64`.
! An allocated vector of size 0 also gives 0.
! The lower bound of `VALUE` does not matter.
!
! Returns:
!   ans : INTEGER(I4B) - `SIZE(VALUE)` if allocated, otherwise 0
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{SIZE}(\mathrm{VALUE}), & \text{if VALUE is allocated} \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 2](|base|SafeSizeUtility/examples/SafeSize_test_2.F90)

INTERFACE SafeSize
  MODULE PURE FUNCTION SafeSize4(VALUE) RESULT(ans)
    REAL(REAL32), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize4

  MODULE PURE FUNCTION SafeSize5(VALUE) RESULT(ans)
    REAL(REAL64), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize5
END INTERFACE SafeSize

!----------------------------------------------------------------------------
!                                                                 SafeSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-19
! summary: Size of an allocatable logical vector, or 0 if not allocated.
!
! Returns the size of an allocatable logical vector.
! If `VALUE` is not allocated, it returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - `SIZE(VALUE)` if allocated, otherwise 0
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{SIZE}(\mathrm{VALUE}), & \text{if VALUE is allocated} \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 3](|base|SafeSizeUtility/examples/SafeSize_test_3.F90)

INTERFACE SafeSize
  MODULE PURE FUNCTION SafeSize7(VALUE) RESULT(ans)
    LOGICAL(LGT), ALLOCATABLE, INTENT(IN) :: VALUE(:)
    !! input vector, allocated or not
    INTEGER(I4B) :: ans
    !! size of `VALUE`, or 0 if not allocated
  END FUNCTION SafeSize7
END INTERFACE SafeSize

END MODULE SafeSizeUtility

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

MODULE RealVector_ShallowCopyMethods
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64

IMPLICIT NONE

PRIVATE
PUBLIC :: ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-28
! summary: Allocate a real array `Y` with the size of a real array `X`
!
! Gives `Y` the same size as `X`, without copying the values of `X`.
! Every entry of `Y` is set to zero.
!
! The kinds of `Y` and `X` can be `REAL32` or `REAL64`, in any
! combination. The four specific procedures cover the four combinations.
!
! If `Y` is already allocated, it is reallocated to the size of `X`.
! Its old values are lost.
!
! Examples
!
! - [test 1](|base|RealVector/examples/ShallowCopy_test_1.F90)

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy1a(Y, X)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL32` array, allocated with `SIZE(X)` and set to zero
    REAL(REAL32), INTENT(IN) :: X(:)
    !! `REAL32` array, only its size is used
  END SUBROUTINE obj_ShallowCopy1a

  MODULE PURE SUBROUTINE obj_ShallowCopy1b(Y, X)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL64` array, allocated with `SIZE(X)` and set to zero
    REAL(REAL64), INTENT(IN) :: X(:)
    !! `REAL64` array, only its size is used
  END SUBROUTINE obj_ShallowCopy1b

  MODULE PURE SUBROUTINE obj_ShallowCopy1c(Y, X)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL64` array, allocated with `SIZE(X)` and set to zero
    REAL(REAL32), INTENT(IN) :: X(:)
    !! `REAL32` array, only its size is used
  END SUBROUTINE obj_ShallowCopy1c

  MODULE PURE SUBROUTINE obj_ShallowCopy1d(Y, X)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL32` array, allocated with `SIZE(X)` and set to zero
    REAL(REAL64), INTENT(IN) :: X(:)
    !! `REAL64` array, only its size is used
  END SUBROUTINE obj_ShallowCopy1d
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate the values of a `RealVector_` like those of another
!
! Gives `Y%val` the same size as `X%val`, without copying the values.
! Every entry of `Y%val` is set to zero.
!
! If `Y%val` is already allocated, it is reallocated. Its old values
! are lost.
!
! If `X%val` is not allocated, `Y%val` is allocated with size 0.
!
! Examples
!
! - [test 2](|base|RealVector/examples/ShallowCopy_test_2.F90)
! - [test 8](|base|RealVector/examples/ShallowCopy_test_8.F90)
!   uses an unallocated `X%val`

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy2(Y, X)
    TYPE(RealVector_), INTENT(INOUT) :: Y
    !! vector whose `val` is allocated with `SIZE(X%val)`
    CLASS(RealVector_), INTENT(IN) :: X
    !! vector, only the size of `val` is used
  END SUBROUTINE obj_ShallowCopy2
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate an array of `RealVector_` like another array
!
! Gives `Y` the same size as `X`. Then it gives each `Y(i)%val` the
! size of `X(i)%val`, without copying the values. Every entry is set to
! zero.
!
! If `Y` is allocated with another size, it is reallocated.
! If `Y` is allocated with the same size, it is kept.
! If `X(i)%val` is not allocated, `Y(i)%val` is allocated with size 0.
!
! Examples
!
! - [test 3](|base|RealVector/examples/ShallowCopy_test_3.F90)
! - [test 8](|base|RealVector/examples/ShallowCopy_test_8.F90)
!   uses an unallocated `X(i)%val`

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy3(Y, X)
    TYPE(RealVector_), INTENT(INOUT), ALLOCATABLE :: Y(:)
    !! vectors, allocated with `SIZE(X)`
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! vectors, only the sizes of the `val` components are used
  END SUBROUTINE obj_ShallowCopy3
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate one `RealVector_` as large as an array of them
!
! Gives `Y%val` the total size of all `X(i)%val`, without copying the
! values. Every entry of `Y%val` is set to zero.
!
! If `Y%val` is already allocated, it is reallocated. Its old values
! are lost.
!
! An `X(i)` with unallocated `val` counts as size 0.
!
! Examples
!
! - [test 4](|base|RealVector/examples/ShallowCopy_test_4.F90)
! - [test 8](|base|RealVector/examples/ShallowCopy_test_8.F90)
!   uses an unallocated `X(i)%val`

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy4(Y, X)
    TYPE(RealVector_), INTENT(INOUT) :: Y
    !! vector whose `val` is allocated with the total size of `X`
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! vectors, the sizes of their `val` components are added
  END SUBROUTINE obj_ShallowCopy4
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate a `RealVector_` with the size of a real array
!
! Gives `Y%val` the size of `X`, without copying the values of `X`.
! Every entry of `Y%val` is set to zero.
!
! `X` can be a `REAL32` or a `REAL64` array.
!
! If `Y%val` is already allocated, it is reallocated. Its old values
! are lost.
!
! Examples
!
! - [test 5](|base|RealVector/examples/ShallowCopy_test_5.F90)

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy5a(Y, X)
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! vector whose `val` is allocated with `SIZE(X)`
    REAL(REAL32), INTENT(IN) :: X(:)
    !! `REAL32` array, only its size is used
  END SUBROUTINE obj_ShallowCopy5a
  MODULE PURE SUBROUTINE obj_ShallowCopy5b(Y, X)
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! vector whose `val` is allocated with `SIZE(X)`
    REAL(REAL64), INTENT(IN) :: X(:)
    !! `REAL64` array, only its size is used
  END SUBROUTINE obj_ShallowCopy5b
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate a real array with the size of a `RealVector_`
!
! Gives `Y` the size of `X%val`, without copying the values of `X`.
! Every entry of `Y` is set to zero.
!
! `Y` can be a `REAL32` or a `REAL64` array.
!
! If `Y` is already allocated, it is reallocated. Its old values are
! lost.
!
! If `X%val` is not allocated, `Y` is allocated with size 0.
!
! Examples
!
! - [test 6](|base|RealVector/examples/ShallowCopy_test_6.F90)
! - [test 8](|base|RealVector/examples/ShallowCopy_test_8.F90)
!   uses an unallocated `X%val`

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy6a(Y, X)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL32` array, allocated with `SIZE(X%val)` and set to zero
    CLASS(RealVector_), INTENT(IN) :: X
    !! vector, only the size of `val` is used
  END SUBROUTINE obj_ShallowCopy6a
  MODULE PURE SUBROUTINE obj_ShallowCopy6b(Y, X)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL64` array, allocated with `SIZE(X%val)` and set to zero
    CLASS(RealVector_), INTENT(IN) :: X
    !! vector, only the size of `val` is used
  END SUBROUTINE obj_ShallowCopy6b
END INTERFACE ShallowCopy

!----------------------------------------------------------------------------
!                                            ShallowCopy@ShallowCopyMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Allocate a real array as large as an array of `RealVector_`
!
! Gives `Y` the total size of all `X(i)%val`, without copying the
! values of `X`. Every entry of `Y` is set to zero.
!
! `Y` can be a `REAL32` or a `REAL64` array.
!
! If `Y` is already allocated, it is reallocated. Its old values are
! lost.
!
! Examples
!
! - [test 7](|base|RealVector/examples/ShallowCopy_test_7.F90)

INTERFACE ShallowCopy
  MODULE PURE SUBROUTINE obj_ShallowCopy7a(Y, X)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL32` array, allocated with the total size of all `X(i)%val`
    !! and set to zero
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! array of vectors, only the sizes of `val` are used
  END SUBROUTINE obj_ShallowCopy7a
  MODULE PURE SUBROUTINE obj_ShallowCopy7b(Y, X)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! `REAL64` array, allocated with the total size of all `X(i)%val`
    !! and set to zero
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! array of vectors, only the sizes of `val` are used
  END SUBROUTINE obj_ShallowCopy7b
END INTERFACE ShallowCopy

END MODULE RealVector_ShallowCopyMethods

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

MODULE RealVector_GetMethods
USE GlobalData, ONLY: DFP, I4B, LGT, REAL32, REAL64

USE BaseType, ONLY: RealVector_, DOF_

IMPLICIT NONE
PRIVATE

PUBLIC :: GetIndex
PUBLIC :: Get
PUBLIC :: IsPresent
PUBLIC :: GetPointer

!----------------------------------------------------------------------------
!                                                    GetPointer@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a pointer to the values stored in [[RealVector_]]
!
! Returns a pointer to the whole array `obj%val`.
! The pointer shares memory with `obj`, so it makes no copy.
! Writing through the pointer changes `obj`.
!
! @note
! The pointer is valid only while `obj` exists and is not reallocated.
! @endnote
!
! @warning
! The actual argument `obj` must have the `TARGET` attribute.
! Without it, the pointer is undefined after the call.
! The compiler does not warn about this.
! `obj` is `INTENT(IN)`, but writes through the pointer change it.
! @endwarning
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetPointer_test_1.F90)
!
! See also: [[obj_GetPointer2]]

INTERFACE GetPointer
  MODULE FUNCTION obj_GetPointer1(obj) RESULT(val)
    TYPE(RealVector_), INTENT(IN), TARGET :: obj
    !! the real vector
    REAL(DFP), POINTER :: val(:)
    !! pointer to `obj%val`
  END FUNCTION obj_GetPointer1
END INTERFACE GetPointer

!----------------------------------------------------------------------------
!                                                    GetPointer@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a pointer to the values of one degree of freedom
!
! Returns a pointer to the values of degree of freedom `idof` in
! `obj%val`.
! The pointer is a strided slice of `obj%val`, whose range and stride
! come from `dofobj`.
! It shares memory with `obj` and makes no copy.
! Writing through the pointer changes `obj`.
!
! @note
! The pointer is valid only while `obj` exists and is not reallocated.
! @endnote
!
! @warning
! The actual argument `obj` must have the `TARGET` attribute.
! Without it, the pointer is undefined after the call.
! The compiler does not warn about this.
! `obj` is `INTENT(IN)`, but writes through the pointer change it.
! @endwarning
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetPointer_test_1.F90)
!
! See also: [[obj_GetPointer1]]

INTERFACE GetPointer
  MODULE FUNCTION obj_GetPointer2(obj, dofobj, idof) RESULT(val)
    TYPE(RealVector_), INTENT(IN), TARGET :: obj
    !! the real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
    REAL(DFP), POINTER :: val(:)
    !! pointer to the values of `idof`
  END FUNCTION obj_GetPointer2
END INTERFACE GetPointer

!----------------------------------------------------------------------------
!                                                         GetIndex@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns the index of a value in [[RealVector_]]
!
! Finds `VALUE` in `obj`.
! An entry of `obj` matches when it differs from `VALUE` by at most
! `tol`.
! The result is the first matching position, or 0 if no entry matches.
! If `obj` is empty or not allocated, the result is 0.
!
! If `tol` is absent, it is `1.0E-10`.
!
! Changes:
!   - 2026-12-06: Use `tol` and return 0 when no entry matches, like
!     [[obj_GetIndex2]]. Before, the result was the nearest entry.
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetIndex_test_1.F90)
! - [test 2](|base|RealVector/examples/GetIndex_test_2.F90)
!
! See also: [[obj_GetIndex2]], [[obj_IsPresent1]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex1(obj, VALUE, tol) RESULT(Ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to look for
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance of the match, default `1.0E-10`
    INTEGER(I4B) :: Ans
    !! position in `obj`, 0 if not found
  END FUNCTION obj_GetIndex1
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                           IndexOf@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns the indices of several values in [[RealVector_]]
!
! Finds each entry of `VALUE` in `obj`.
! An entry of `obj` matches when it differs from the searched value by
! at most `tol`.
! The result has the same size as `VALUE`.
! `Ans(j)` is the first matching position for `VALUE(j)`, or 0 if no
! entry matches.
! If `obj%val` is not allocated, every `Ans(j)` is 0.
!
! If `tol` is absent, it is `1.0E-10`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetIndex_test_1.F90)
!
! See also: [[obj_GetIndex1]], [[obj_IsPresent2]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex2(obj, VALUE, tol) RESULT(Ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to look for
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance of the match, default `1.0E-10`
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! positions in `obj`, `SIZE(Ans) = SIZE(VALUE)`, 0 if not found
  END FUNCTION obj_GetIndex2
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                       IsPresent@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns true if a value is present in [[RealVector_]]
!
! Returns `.TRUE.` if some entry of `obj` differs from `VALUE` by at
! most `tol`.
! Otherwise it returns `.FALSE.`.
! If `obj%val` is not allocated, it returns `.FALSE.`.
!
! If `tol` is absent, it is `1.0E-10`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/IsPresent_test_1.F90)
!
! See also: [[obj_IsPresent2]], [[obj_GetIndex1]]

INTERFACE IsPresent
  MODULE PURE FUNCTION obj_IsPresent1(obj, VALUE, tol) RESULT(Ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to look for
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance of the match, default `1.0E-10`
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `obj` holds the value
  END FUNCTION obj_IsPresent1
END INTERFACE IsPresent

!----------------------------------------------------------------------------
!                                                         IsPresentGetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns which values of a list are present in [[RealVector_]]
!
! Checks each entry of `VALUE` against `obj`.
! `Ans(j)` is `.TRUE.` if some entry of `obj` differs from `VALUE(j)`
! by at most `tol`.
! Otherwise `Ans(j)` is `.FALSE.`.
! If `obj%val` is not allocated, every `Ans(j)` is `.FALSE.`.
!
! If `tol` is absent, it is `1.0E-10`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/IsPresent_test_1.F90)
!
! See also: [[obj_IsPresent1]], [[obj_GetIndex2]]

INTERFACE IsPresent
  MODULE PURE FUNCTION obj_IsPresent2(obj, VALUE, tol) RESULT(Ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to look for
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance of the match, default `1.0E-10`
    LOGICAL(LGT), ALLOCATABLE :: Ans(:)
    !! `SIZE(Ans) = SIZE(VALUE)`, `.TRUE.` where `obj` holds the value
  END FUNCTION obj_IsPresent2
END INTERFACE IsPresent

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of [[RealVector_]] as integers
!
! Returns a copy of all entries of `obj` as integers.
! The function cuts each entry toward zero with `INT`.
! If `obj` is empty, the result has size 0.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Get_test_1.F90)
!
! See also: [[obj_Get2]], [[obj_Get3]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get1(obj, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! entries of `obj`, `SIZE(ans) = SIZE(obj%val)`
  END FUNCTION obj_Get1
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected values of [[RealVector_]] as integers
!
! Returns the entries of `obj` at the positions in `nodenum`, in that
! order.
! The function cuts each entry toward zero with `INT`.
!
! @note
! Every value of `nodenum` must lie in `1:SIZE(obj%val)`. The routine
! does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Get_test_1.F90)
!
! See also: [[obj_Get1]], [[obj_Get3]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get2(obj, nodenum, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to return
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! selected entries, `SIZE(ans) = SIZE(nodenum)`
  END FUNCTION obj_Get2
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of [[RealVector_]] as integers
!
! Returns the entries `obj%val(istart:iend:stride)` as integers.
! The function cuts each entry toward zero with `INT`.
! The stride may be negative, with `istart` larger than `iend`.
!
! @note
! `stride` must not be 0, and the range must lie in
! `1:SIZE(obj%val)`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Get_test_1.F90)
!
! See also: [[obj_Get1]], [[obj_Get2]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get3(obj, istart, iend, stride, dataType) &
    RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! selected entries,
    !! `SIZE(ans) = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get3
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of [[RealVector_]] as a real vector
!
! Returns a copy of all entries of `obj`.
! The kind of `dataType` selects the kind of the result.
! `obj_Get4a` returns `REAL32` and `obj_Get4b` returns `REAL64`.
! If `obj` is empty, the result has size 0.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Get_test_2.F90)
!
! See also: [[obj_Get1]], [[obj_Get5a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get4a(obj, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! entries of `obj`, `SIZE(ans) = SIZE(obj%val)`
  END FUNCTION obj_Get4a

  MODULE PURE FUNCTION obj_Get4b(obj, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! entries of `obj`, `SIZE(ans) = SIZE(obj%val)`
  END FUNCTION obj_Get4b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected values of [[RealVector_]] as reals
!
! Returns the entries of `obj` at the positions in `nodenum`, in that
! order.
! The kind of `dataType` selects the kind of the result.
! `obj_Get5a` returns `REAL32` and `obj_Get5b` returns `REAL64`.
!
! @note
! Every value of `nodenum` must lie in `1:SIZE(obj%val)`. The routine
! does not check this.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/Get_test_2.F90)
!
! See also: [[obj_Get2]], [[obj_Get4a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get5a(obj, nodenum, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to return
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! selected entries, `SIZE(ans) = SIZE(nodenum)`
  END FUNCTION obj_Get5a
  MODULE PURE FUNCTION obj_Get5b(obj, nodenum, dataType) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to return
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! selected entries, `SIZE(ans) = SIZE(nodenum)`
  END FUNCTION obj_Get5b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of [[RealVector_]] as reals
!
! Returns the entries `obj%val(istart:iend:stride)`.
! The result has kind `DFP`.
! The stride may be negative, with `istart` larger than `iend`.
!
! @note
! `stride` must not be 0, and the range must lie in
! `1:SIZE(obj%val)`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/Get_test_2.F90)
!
! See also: [[obj_Get3]], [[obj_Get5a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get6(obj, istart, iend, stride, dataType) &
    RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    REAL(DFP), INTENT(IN) :: dataType
    !! selects the `DFP` result, its value is not used
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! selected entries,
    !! `SIZE(ans) = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get6
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                     Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of an array of [[RealVector_]] as integers
!
! Joins the entries of all elements of `obj`, in order, into one integer
! vector.
! The function cuts each entry toward zero.
! An element whose `val` is not allocated adds no entries.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Get_test_3.F90)
!
! See also: [[obj_Get8]], [[obj_Get9]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get7(obj, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: val(:)
    !! joined entries, size is the sum of the sizes of `obj(i)`
  END FUNCTION obj_Get7
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected entries of an array of [[RealVector_]] as
!   integers
!
! Takes the entries at the positions in `nodenum` from each element of
! `obj`.
! It joins them, in the order of `obj`, into one integer vector.
! The function cuts each entry toward zero.
!
! @note
! Every value of `nodenum` must lie in the range of each `obj(i)%val`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 3](|base|RealVector/examples/Get_test_3.F90)
!
! See also: [[obj_Get7]], [[obj_Get9]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get8(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to take from each `obj(i)`
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: val(:)
    !! joined entries, `SIZE(val) = SIZE(obj) * SIZE(nodenum)`
  END FUNCTION obj_Get8
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of an array of [[RealVector_]] as
!   integers
!
! Takes the entries `obj(i)%val(istart:iend:stride)` from each element
! of `obj`.
! It joins them, in the order of `obj`, into one integer vector.
! The function cuts each entry toward zero.
!
! @note
! `stride` must not be 0, and the range must lie in the range of each
! `obj(i)%val`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 3](|base|RealVector/examples/Get_test_3.F90)
!
! See also: [[obj_Get7]], [[obj_Get8]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get9(obj, istart, iend, stride, dataType) &
    RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: istart
    !! first position of the range
    INTEGER(I4B), INTENT(IN) :: iend
    !! last position of the range
    INTEGER(I4B), INTENT(IN) :: stride
    !! step of the range
    INTEGER(I4B), INTENT(IN) :: dataType
    !! selects the integer result, its value is not used
    INTEGER(I4B), ALLOCATABLE :: val(:)
    !! joined entries
    !! `SIZE(val) = SIZE(obj) * M`, with
    !! `M = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get9
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of an array of [[RealVector_]] as reals
!
! Joins the entries of all elements of `obj`, in order, into one real
! vector.
! The kind of `dataType` selects the kind of the result.
! `obj_Get10a` returns `REAL32` and `obj_Get10b` returns `REAL64`.
! An element whose `val` is not allocated adds no entries.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Get_test_4.F90)
!
! See also: [[obj_Get7]], [[obj_Get11a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get10a(obj, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    REAL(REAL32), ALLOCATABLE :: val(:)
    !! joined entries, size is the sum of the sizes of `obj(i)`
  END FUNCTION obj_Get10a

  MODULE PURE FUNCTION obj_Get10b(obj, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    REAL(REAL64), ALLOCATABLE :: val(:)
    !! joined entries, size is the sum of the sizes of `obj(i)`
  END FUNCTION obj_Get10b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                     Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected entries of an array of [[RealVector_]] as reals
!
! Takes the entries at the positions in `nodenum` from each element of
! `obj`.
! It joins them, in the order of `obj`, into one real vector.
! The kind of `dataType` selects the kind of the result.
! `obj_Get11a` returns `REAL32` and `obj_Get11b` returns `REAL64`.
!
! @note
! Every value of `nodenum` must lie in the range of each `obj(i)%val`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/Get_test_4.F90)
!
! See also: [[obj_Get8]], [[obj_Get12a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get11a(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to take from each `obj(i)`
    REAL(REAL32), ALLOCATABLE :: val(:)
    !! joined entries, `SIZE(val) = SIZE(obj) * SIZE(nodenum)`
  END FUNCTION obj_Get11a

  MODULE PURE FUNCTION obj_Get11b(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to take from each `obj(i)`
    REAL(REAL64), ALLOCATABLE :: val(:)
    !! joined entries, `SIZE(val) = SIZE(obj) * SIZE(nodenum)`
  END FUNCTION obj_Get11b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of an array of [[RealVector_]] as reals
!
! Takes the entries `obj(i)%val(istart:iend:stride)` from each element
! of `obj`.
! It joins them, in the order of `obj`, into one real vector.
! The kind of `dataType` selects the kind of the result.
! `obj_Get12a` returns `REAL32` and `obj_Get12b` returns `REAL64`.
!
! @note
! `stride` must not be 0, and the range must lie in the range of each
! `obj(i)%val`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/Get_test_4.F90)
!
! See also: [[obj_Get9]], [[obj_Get11a]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get12a(obj, istart, iend, stride, dataType) &
    RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    REAL(REAL32), ALLOCATABLE :: val(:)
    !! joined entries
    !! `SIZE(val) = SIZE(obj) * M`, with
    !! `M = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get12a

  MODULE PURE FUNCTION obj_Get12b(obj, istart, iend, stride, &
    & dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    REAL(REAL64), ALLOCATABLE :: val(:)
    !! joined entries
    !! `SIZE(val) = SIZE(obj) * M`, with
    !! `M = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get12b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Joins an array of [[RealVector_]] into one [[RealVector_]]
!
! Joins the entries of all elements of `obj`, in order, into one
! [[RealVector_]].
!
! Examples
!
! - [test 5](|base|RealVector/examples/Get_test_5.F90)
!
! See also: [[obj_Get10b]], [[obj_Get14]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get13(obj, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    TYPE(RealVector_), INTENT(IN) :: dataType
    !! selects the [[RealVector_]] result, its value is not used
    TYPE(RealVector_) :: val
    !! joined entries, size is the sum of the sizes of `obj(i)`
  END FUNCTION obj_Get13
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected entries of an array of [[RealVector_]] as one
!   [[RealVector_]]
!
! Takes the entries at the positions in `nodenum` from each element of
! `obj`.
! It joins them, in the order of `obj`, into one [[RealVector_]].
!
! @note
! Every value of `nodenum` must lie in the range of each `obj(i)%val`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/Get_test_5.F90)
!
! See also: [[obj_Get11b]], [[obj_Get13]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get14(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to take from each `obj(i)`
    TYPE(RealVector_), INTENT(IN) :: dataType
    !! selects the [[RealVector_]] result, its value is not used
    TYPE(RealVector_) :: val
    !! joined entries, size `SIZE(obj) * SIZE(nodenum)`
  END FUNCTION obj_Get14
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of an array of [[RealVector_]] as one
!   [[RealVector_]]
!
! Takes the entries `obj(i)%val(istart:iend:stride)` from each element
! of `obj`.
! It joins them, in the order of `obj`, into one [[RealVector_]].
!
! @note
! `stride` must not be 0, and the range must lie in the range of each
! `obj(i)%val`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/Get_test_5.F90)
!
! See also: [[obj_Get12b]], [[obj_Get14]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get15(obj, istart, iend, stride, &
                                 dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    TYPE(RealVector_), INTENT(IN) :: dataType
    !! selects the [[RealVector_]] result, its value is not used
    TYPE(RealVector_) :: val
    !! joined entries
    !! `SIZE(val) = SIZE(obj) * M`, with
    !! `M = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get15
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected entries of [[RealVector_]] as a
!   [[RealVector_]]
!
! Returns the entries of `obj` at the positions in `nodenum`, in that
! order, as a new [[RealVector_]].
!
! @note
! Every value of `nodenum` must lie in `1:SIZE(obj%val)`. The routine
! does not check this.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/Get_test_5.F90)
!
! See also: [[obj_Get5b]], [[obj_Get17]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get16(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to return
    TYPE(RealVector_), INTENT(IN) :: dataType
    !! selects the [[RealVector_]] result, its value is not used
    TYPE(RealVector_) :: val
    !! selected entries, `SIZE(val) = SIZE(nodenum)`
  END FUNCTION obj_Get16
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of [[RealVector_]] as a [[RealVector_]]
!
! Returns the entries `obj%val(istart:iend:stride)` as a new
! [[RealVector_]].
! The stride may be negative, with `istart` larger than `iend`.
!
! @note
! `stride` must not be 0, and the range must lie in
! `1:SIZE(obj%val)`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/Get_test_5.F90)
!
! See also: [[obj_Get6]], [[obj_Get16]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get17(obj, istart, iend, stride, &
                                 dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    TYPE(RealVector_), INTENT(IN) :: dataType
    !! selects the [[RealVector_]] result, its value is not used
    TYPE(RealVector_) :: val
    !! selected entries,
    !! `SIZE(val) = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get17
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns one entry of [[RealVector_]] as a real scalar
!
! Returns the entry `obj%val(nodenum)`.
! The kind of `dataType` selects the kind of the result.
! `obj_Get18a` returns `REAL32` and `obj_Get18b` returns `REAL64`.
!
! @note
! `nodenum` must lie in `1:SIZE(obj%val)`. The routine does not check
! this.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/Get_test_2.F90)
!
! See also: [[obj_Get5a]], [[obj_Get2]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get18a(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! position of the entry to return
    REAL(REAL32), INTENT(IN) :: dataType
    !! selects the `REAL32` result, its value is not used
    REAL(REAL32) :: val
    !! the entry `obj%val(nodenum)`
  END FUNCTION obj_Get18a

  MODULE PURE FUNCTION obj_Get18b(obj, nodenum, dataType) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! position of the entry to return
    REAL(REAL64), INTENT(IN) :: dataType
    !! selects the `REAL64` result, its value is not used
    REAL(REAL64) :: val
    !! the entry `obj%val(nodenum)`
  END FUNCTION obj_Get18b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of [[RealVector_]] as a `DFP` array
!
! Returns a copy of `obj%val`.
! If `obj%val` is not allocated, it returns an array of size 0.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get4b]], [[obj_Get22]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get19(obj) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! all values, `SIZE(ans) = SIZE(obj%val)`
  END FUNCTION obj_Get19
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected values of [[RealVector_]] as a `DFP` array
!
! Returns the entries of `obj` at the positions in `nodenum`, in that
! order.
! If `obj%val` is not allocated, it returns an array of size 0.
!
! @note
! Every value of `nodenum` must lie in `1:SIZE(obj%val)`. The routine
! does not check this.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get5b]], [[obj_Get23]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get20(obj, nodenum) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to return
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! selected entries, `SIZE(ans) = SIZE(nodenum)`
  END FUNCTION obj_Get20
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of [[RealVector_]] as a `DFP` array
!
! Returns the entries `obj%val(istart:iend:stride)`.
! The stride may be negative, with `istart` larger than `iend`.
! If `obj%val` is not allocated, it returns an array of size 0.
!
! @note
! `stride` must not be 0, and the range must lie in
! `1:SIZE(obj%val)`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get6]], [[obj_Get24]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get21(obj, istart, iend, stride) &
    RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the real vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! selected entries,
    !! `SIZE(ans) = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get21
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of an array of [[RealVector_]] as a `DFP`
!   array
!
! Joins the values `obj(i)%val` of all elements of `obj`, in order, into
! one array.
! An element whose `val` is not allocated adds no entries.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get19]], [[obj_Get13]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get22(obj) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    REAL(DFP), ALLOCATABLE :: val(:)
    !! joined values, size is the sum of the sizes of `obj(i)%val`
  END FUNCTION obj_Get22
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                     Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns selected entries of an array of [[RealVector_]] as a
!   `DFP` array
!
! Takes the entries at the positions in `nodenum` from each element of
! `obj`.
! It joins them, in the order of `obj`, into one array.
!
! @note
! Every value of `nodenum` must lie in the range of each `obj(i)%val`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get20]], [[obj_Get14]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get23(obj, nodenum) RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! positions of the entries to take from each `obj(i)`
    REAL(DFP), ALLOCATABLE :: val(:)
    !! joined entries, size `SIZE(obj) * SIZE(nodenum)`
  END FUNCTION obj_Get23
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a strided range of an array of [[RealVector_]] as a
!   `DFP` array
!
! Takes the entries `obj(i)%val(istart:iend:stride)` from each element
! of `obj`.
! It joins them, in the order of `obj`, into one array.
!
! @note
! `stride` must not be 0, and the range must lie in the range of each
! `obj(i)%val`. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/Get_test_6.F90)
!
! See also: [[obj_Get21]], [[obj_Get12b]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get24(obj, istart, iend, stride) &
    RESULT(val)
    TYPE(RealVector_), INTENT(IN) :: obj(:)
    !! array of real vectors
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step of the range
    REAL(DFP), ALLOCATABLE :: val(:)
    !! joined entries
    !! `SIZE(val) = SIZE(obj) * M`, with
    !! `M = MAX(0, (iend - istart + stride) / stride)`
  END FUNCTION obj_Get24
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns one value of a degree of freedom at one node
!
! Returns the value of the degree of freedom `idof` of the variable
! `ivar` at the node `nodenum`.
! The position comes from `dofobj`.
!
! @note
! The node must exist in `dofobj`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Get_test_7.F90)
!
! See also: [[obj_Get26]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get25(obj, dofobj, nodenum, ivar, idof) &
    RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP) :: ans
    !! value at `nodenum`
  END FUNCTION obj_Get25
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns one degree of freedom of a variable at some nodes
!
! Returns the values of the degree of freedom `idof` of the variable
! `ivar` at the nodes in `nodenum`.
! The positions come from `dofobj`.
!
! @note
! Every node in `nodenum` must exist in `dofobj`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Get_test_7.F90)
!
! See also: [[obj_Get25]], [[obj_Get27]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get26(obj, dofobj, nodenum, ivar, idof) &
    RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP) :: ans(SIZE(nodenum))
    !! values at `nodenum`, in the order of `nodenum`
  END FUNCTION obj_Get26
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all components of a variable at some nodes
!
! Returns the values of every degree of freedom of the variable `ivar`
! at the nodes in `nodenum`.
! The positions come from `dofobj`.
!
! @note
! Every node in `nodenum` must exist in `dofobj`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Get_test_7.F90)
!
! See also: [[obj_Get26]], [[obj_Get28]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get27(obj, dofobj, nodenum, ivar) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! values of all components of `ivar` at `nodenum`
  END FUNCTION obj_Get27
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns the values of one space-time component at some nodes
!
! Returns the values of the component (`spacecompo`, `timecompo`) of
! the variable `ivar` at the nodes in `nodenum`.
! The positions come from `dofobj`.
!
! @note
! The component must exist in `dofobj`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Get_test_7.F90)
!
! See also: [[obj_Get26]], [[obj_Get27]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get28(obj, dofobj, nodenum, &
                                 ivar, spacecompo, timecompo) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! values at `nodenum`, in the order of `nodenum`
  END FUNCTION obj_Get28
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns all values of one degree of freedom of [[RealVector_]]
!
! Returns the values of the degree of freedom `idof` at every node.
! The positions come from `dofobj`.
!
! @note
! `idof` must be a valid degree of freedom of `dofobj`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Get_test_7.F90)
!
! See also: [[obj_Get12b]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get29(obj, dofobj, idof) RESULT(ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! real vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom to extract, counted over all variables
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! values of `idof`, one per node
  END FUNCTION obj_Get29
END INTERFACE Get

END MODULE RealVector_GetMethods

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
!
! This file contains the interpolation methods interfaces

MODULE ElemshapeData_ScalarInterpolMethods
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: FEVariable_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: GetInterpolation
PUBLIC :: GetInterpolation_
PUBLIC :: Interpolation
PUBLIC :: STInterpolation

!----------------------------------------------------------------------------
!                                                    GetInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Interpolation of scalar nodal values, with allocation
!
! Interpolates the scalar nodal values `val(nns)` at the quadrature
! points of `obj`. It reallocates `ans(nips)`.
!
! Formula:
!   $$ ans(ips) = \sum_I N(I, ips) \, val(I) $$
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! first block
!
! See also: [[obj_GetInterpolation_1]], [[obj_Interpolation1]]

INTERFACE GetInterpolation
  MODULE PURE SUBROUTINE obj_GetInterpolation1(obj, ans, val)
    CLASS(ElemShapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:)
    !! Interpolation value of of scalar
    REAL(DFP), INTENT(IN) :: val(:)
    !! spatial nodal values of scalar
  END SUBROUTINE obj_GetInterpolation1
END INTERFACE GetInterpolation

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar nodal values, without allocation
!
! Interpolates `val` like [[obj_GetInterpolation1]].
! It writes into the existing `ans` and returns the used size in
! `tsize`.
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! first block
!
! See also: [[obj_GetInterpolation1]], [[obj_GetInterpolation_2]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_1(obj, ans, val, tsize)
    CLASS(ElemShapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:)
    !! nodal values, val(nns)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
  END SUBROUTINE obj_GetInterpolation_1
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar nodal values with scale
!
! Interpolates `val` like [[obj_GetInterpolation_1]].
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
!
! It uses only the first `MIN(SIZE(val), obj%nns)` nodes.
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! first block, with `scale = 2`
!
! See also: [[obj_GetInterpolation_1]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_2(obj, ans, val, tsize, scale, &
                                             addContribution)
    CLASS(ElemShapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:)
    !! nodal values, val(nns)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
  END SUBROUTINE obj_GetInterpolation_2
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                    GetInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-01
! summary: Interpolation of scalar space-time nodal values at one time point
!
! Interpolates the space-time nodal values `val(nns, nnt)` at one time
! point. `obj` is the shape data at that time quadrature point.
! It reallocates `ans(nips)`.
! With no contributing time nodes, it returns zero at every point.
!
! Formula:
!   $$ ans(ips) = \sum_a T(a) \sum_I N(I, ips) \, val(I, a) $$
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! second block
!
! - [test 16](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_16.F90)
!
! See also: [[obj_GetInterpolation_3]], [[obj_STInterpolation1]]

INTERFACE GetInterpolation
  MODULE PURE SUBROUTINE obj_GetInterpolation2(obj, ans, val)
    CLASS(STElemShapeData_), INTENT(IN) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(INOUT), ALLOCATABLE :: ans(:)
    !! Interpolation of scalar
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values of scalar
    !! val(I,a) where I is the node number and a is the time level
  END SUBROUTINE obj_GetInterpolation2
END INTERFACE GetInterpolation

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-29
! summary: Interpolation of scalar space-time nodal values, without allocation
!
! Interpolates `val` like [[obj_GetInterpolation2]].
! It writes into the existing `ans` and returns the used size in
! `tsize`.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! first block
!
! See also: [[obj_GetInterpolation2]], [[obj_GetInterpolation_4]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_3(obj, ans, val, tsize)
    CLASS(STElemShapeData_), INTENT(IN) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values, val(nns, nnt)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
  END SUBROUTINE obj_GetInterpolation_3
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-29
! summary: Interpolation of scalar space-time nodal values with scale
!
! Interpolates `val` like [[obj_GetInterpolation_3]].
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
!
! It uses only the first `MIN(SIZE(val, 2), obj%nnt)` time nodes.
! It returns `tsize = obj%nips`, including when no time nodes contribute.
! With no contributions, replacement clears the active output.
! Accumulation leaves the active output untouched.
! Neither mode changes entries beyond `obj%nips`.
!
! Changes:
!   - 2026-11-21: Define the active size for zero time-node contributions.
!
! Examples
!
! - [test 16](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_16.F90)
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! first block
!
! See also: [[obj_GetInterpolation_3]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_4(obj, ans, val, tsize, scale, &
                                             addContribution)
    CLASS(STElemShapeData_), INTENT(IN) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values, val(nns, nnt)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
  END SUBROUTINE obj_GetInterpolation_4
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                    GetInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-01
! summary: Interpolation of scalar space-time nodal values at all time points
!
! Interpolates the space-time nodal values `val(nns, nnt)` at all time
! points. Here `obj(ipt)` is the shape data at time quadrature point
! `ipt`. It reallocates `ans(nips, nipt)`.
!
! It fills column `ipt` like [[obj_GetInterpolation2]] with `obj(ipt)`.
! If `obj` is empty, it reallocates `ans` to shape `(0, 0)`.
!
! Changes:
!   - 2026-11-21: Handle empty time-point arrays.
!
! Examples
!
! - [test 16](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_16.F90)
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! second block
!
! See also: [[obj_GetInterpolation_5]]

INTERFACE GetInterpolation
  MODULE PURE SUBROUTINE obj_GetInterpolation3(obj, ans, val)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), INTENT(INOUT), ALLOCATABLE :: ans(:, :)
    !! space-time Interpolation of scalar
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values of scalar
  END SUBROUTINE obj_GetInterpolation3
END INTERFACE GetInterpolation

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar space-time nodal values at all time
!   points, without allocation
!
! Interpolates `val` like [[obj_GetInterpolation3]].
! It writes into the existing `ans` and returns the used size in
! `nrow` and `ncol`.
! With empty `obj`, it returns zero sizes and leaves `ans` untouched.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! second block
!
! See also: [[obj_GetInterpolation3]], [[obj_GetInterpolation_6]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_5(obj, ans, val, nrow, ncol)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values, val(nns, nnt)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in ans
  END SUBROUTINE obj_GetInterpolation_5
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-29
! summary: Interpolation of scalar space-time nodal values at all time points
!   with scale
!
! Interpolates `val` like [[obj_GetInterpolation_5]].
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
! With empty `obj`, it returns zero sizes and leaves `ans` untouched.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! second block
!
! See also: [[obj_GetInterpolation_5]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_6(obj, ans, val, nrow, ncol, &
                                             scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolated value
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values, val(nns, nnt)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in ans
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
  END SUBROUTINE obj_GetInterpolation_6
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                    GetInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Interpolation of scalar FEVariable, with allocation
!
! Interpolates the scalar `FEVariable_` `val` at the quadrature points
! of `obj`. It reallocates `ans(nips)`.
!
! - For a nodal `val`, it interpolates with `N`.
! - For a quadrature `val`, it copies the values.
! - For a constant `val`, it repeats the value at every point.
!
! A time-only `val` returns an empty vector.
! A space-time `val` with plain spatial shape data does the same.
!
! Changes:
!   - 2026-11-21: Return empty outputs for unsupported combinations.
!
! Examples
!
! - [test 17](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_17.F90)
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! third block
! - [test 12](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_12.F90)
!   first block, quadrature `val`
!
! See also: [[obj_GetInterpolation_7]]

INTERFACE GetInterpolation
  MODULE PURE SUBROUTINE obj_GetInterpolation4(obj, ans, val)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:)
    !! interpolation of scalar
    TYPE(FEVariable_), INTENT(IN) :: val
    !! Scalar FE variable
  END SUBROUTINE obj_GetInterpolation4
END INTERFACE GetInterpolation

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar FEVariable, without allocation
!
! Interpolates `val` like [[obj_GetInterpolation4]].
! It writes into the existing `ans` and returns the used size in
! `tsize`.
! Unsupported combinations leave `ans` untouched and return `tsize = 0`.
! See [[obj_GetInterpolation_8]] for these combinations.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! third block
!
! See also: [[obj_GetInterpolation4]], [[obj_GetInterpolation_8]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_7(obj, ans, val, tsize)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FEVariable
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
  END SUBROUTINE obj_GetInterpolation_7
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar FEVariable with scale
!
! Interpolates `val` like [[obj_GetInterpolation_7]].
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
!
! A space-time `val` needs `obj` to be a `STElemShapeData_`.
! For a quadrature `val`, `timeIndx` selects the time point.
! The default `timeIndx` is 1.
!
! @note
! A time `val` is not supported. A space-time `val` with a plain
! `ElemShapeData_` is not supported either. Both cases leave `ans`
! untouched and return `tsize = 0`, regardless of `addContribution`.
! @endnote
!
! Changes:
!   - 2026-11-21: Define sizes for unsupported combinations.
!
! Examples
!
! - [test 17](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_17.F90)
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! third block
! - [test 12](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_12.F90)
!   first and second blocks, quadrature `val`
!
! See also: [[obj_GetInterpolation_7]], [[obj_GetInterpolation_9]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_8(obj, ans, val, tsize, scale, &
                                             addContribution, timeIndx)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! interpolated value
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FEVariable
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in ans
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeIndx
    !! time quadrature point index
  END SUBROUTINE obj_GetInterpolation_8
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-03
! summary: Interpolation of scalar FEVariable at one quadrature point
!
! Interpolates `val` at the quadrature point `spaceIndx` and writes it
! in the scalar `ans`. For a space-time `val`, `timeIndx` selects the
! time point.
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
!
! A space-time `val` needs `obj` to be a `STElemShapeData_`.
! A time-only `val` leaves `ans` untouched, regardless of `addContribution`.
! A space-time `val` with plain spatial shape data does the same.
!
! Examples
!
! - [test 17](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_17.F90)
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! third block, at `spaceIndx = 2`
! - [test 12](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_12.F90)
!   third block, constant and space-time `val`
!
! See also: [[obj_GetInterpolation_8]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_9(obj, ans, val, scale, &
                                             addContribution, timeIndx, &
                                             spaceIndx)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(INOUT) :: ans
    !! interpolated value
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FEVariable
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
    INTEGER(I4B), INTENT(IN) :: timeIndx
    !! time quadrature point index
    INTEGER(I4B), INTENT(IN) :: spaceIndx
    !! space quadrature point index
  END SUBROUTINE obj_GetInterpolation_9
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                    GetInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-01
! summary: Interpolation of scalar FEVariable at all time points
!
! Interpolates the scalar `FEVariable_` `val` at all time points.
! Here `obj(ipt)` is the shape data at time quadrature point `ipt`.
! It reallocates `ans(nips, nipt)`.
!
! It fills column `ipt` like [[obj_GetInterpolation_8]] with
! `timeIndx = ipt`.
! If `obj` is empty, it reallocates `ans` to shape `(0, 0)`.
! A time-only `val` with nonempty `obj` returns shape `(0, SIZE(obj))`.
!
! Changes:
!   - 2026-11-21: Handle empty time-point arrays.
!   - 2026-11-21: Return empty outputs for unsupported combinations.
!
! Examples
!
! - [test 16](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_16.F90)
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! third block
!
! - [test 17](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_17.F90)
!
! See also: [[obj_GetInterpolation_10]]

INTERFACE GetInterpolation
  MODULE PURE SUBROUTINE obj_GetInterpolation5(obj, ans, val)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :)
    !! space-time interpolation of scalar
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FE variable
  END SUBROUTINE obj_GetInterpolation5
END INTERFACE GetInterpolation

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-03-03
! summary: Interpolation of scalar FEVariable at all time points, without
!   allocation
!
! Interpolates `val` like [[obj_GetInterpolation5]].
! It writes into the existing `ans` and returns the used size in
! `nrow` and `ncol`.
! A time-only `val` leaves `ans` untouched and returns `nrow = 0`.
! It returns `ncol = SIZE(obj)`.
! With empty `obj`, it returns zero sizes and leaves `ans` untouched.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! fourth block
! - [test 12](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_12.F90)
!   second block, quadrature `val`
!
! See also: [[obj_GetInterpolation5]], [[obj_GetInterpolation_11]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_10(obj, ans, val, nrow, ncol)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolated value
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FEVariable
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in ans
  END SUBROUTINE obj_GetInterpolation_10
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                   GetInterpolation_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-29
! summary: Interpolation of scalar FEVariable at all time points with scale
!
! Interpolates `val` like [[obj_GetInterpolation_10]].
! It adds `scale` times the interpolated value to `ans`.
! If `addContribution` is false, it clears `ans` first.
! A time-only `val` leaves `ans` untouched and returns `nrow = 0`.
! It returns `ncol = SIZE(obj)`.
! With empty `obj`, it returns zero sizes and leaves `ans` untouched.
!
! Examples
!
! - [test 6](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_6.F90)
! fourth block
!
! See also: [[obj_GetInterpolation_10]]

INTERFACE GetInterpolation_
  MODULE PURE SUBROUTINE obj_GetInterpolation_11(obj, ans, val, nrow, ncol, &
                                             scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolated value
    TYPE(FEVariable_), INTENT(IN) :: val
    !! scalar FEVariable
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in ans
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in ans
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor applied to the interpolated value
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, the interpolated value is added to ans
  END SUBROUTINE obj_GetInterpolation_11
END INTERFACE GetInterpolation_

!----------------------------------------------------------------------------
!                                                       Interpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Function form of the interpolation of scalar nodal values
!
! Returns the interpolation of the scalar nodal values `val` at the
! quadrature points of `obj`. The result is `ans(nips)`.
!
! Formula:
!   $$ ans(ips) = \sum_I N(I, ips) \, val(I) $$
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! first block
!
! See also: [[obj_GetInterpolation1]]

INTERFACE Interpolation
  MODULE PURE FUNCTION obj_Interpolation1(obj, val) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    REAL(DFP), INTENT(IN) :: val(:)
    !! nodal values, val(nns)
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! interpolated value
  END FUNCTION obj_Interpolation1
END INTERFACE Interpolation

!----------------------------------------------------------------------------
!                                                     STInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-23
! summary: Function form of the interpolation of scalar space-time nodal
!   values
!
! Returns the interpolation of the space-time nodal values `val` at one
! time point. `obj` is the shape data at that time quadrature point.
! The result is `ans(nips)`.
!
! Formula:
!   $$ ans(ips) = \sum_a T(a) \sum_I N(I, ips) \, val(I, a) $$
!
! Examples
!
! - [test 2](|base|ElemshapeDataInterpol/examples/GetInterpolation_test_2.F90)
! second block
!
! See also: [[obj_GetInterpolation2]]

INTERFACE STInterpolation
  MODULE PURE FUNCTION obj_STInterpolation1(obj, val) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: obj
    !! space-time shape data at one time point
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! space-time nodal values of scalar
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! Interpolation value of `val` at integration points
  END FUNCTION obj_STInterpolation1
END INTERFACE STInterpolation

END MODULE ElemshapeData_ScalarInterpolMethods

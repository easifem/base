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

MODULE ForceVector_Method
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: ForceVector
PUBLIC :: ForceVector_
PUBLIC :: GravityForceVector_
PUBLIC :: InternalForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a unit load on an element
!
! Returns the element force vector for a constant load of value 1.
! The vector has one entry for each node of the element.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector1(test) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! force vector, `SIZE(ans) = test%nns`
  END FUNCTION ForceVector1
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a unit load on an element
!
! Computes the element force vector for a constant load of value 1.
! It writes the result into `ans(1:tsize)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_1(test, ans, tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_1
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a scalar load on an element
!
! Returns the element force vector for a scalar load `c`.
! The vector has one entry for each node of the element.
!
! Formula:
!   $$ F_{I}=\int_{\Omega} c N^{I} d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector2(test, c, crank) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar load
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank tag; selects the scalar form
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! force vector, `SIZE(ans) = test%nns`
  END FUNCTION ForceVector2
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                                ForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a scalar load on an element
!
! Computes the element force vector for a scalar load `c`.
! It writes the result into `ans(1:tsize)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega} c N^{I} d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_2(test, c, crank, ans, tsize, scale, &
                                  addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar load
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank tag; selects the scalar form
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_2
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a vector load on an element
!
! Returns the element force vector for a vector load `c`.
! Use it when the primary unknown is a vector.
! The result is a matrix with one row for each component of `c`.
!
! Formula:
!   $$ F(i,I)=\int_{\Omega}c_{i}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector3(test, c, crank) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector load
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank tag; selects the vector form
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! force vector of shape `(nrow, test%nns)`.
    !! `ans(i, J)` is the value of component `i` at node `J`.
  END FUNCTION ForceVector3
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a vector load on an element
!
! Computes the element force vector for a vector load `c`.
! Use it when the primary unknown is a vector.
! It writes the result into `ans(1:nrow, 1:ncol)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F(i,I)=\int_{\Omega}c_{i}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
! - [test 4](|base|ForceVector/examples/ForceVector__test_4.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_3(test, c, crank, ans, nrow, ncol, &
                                  scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector load
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank tag; selects the vector form
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! force vector.
    !! `ans(i, J)` is the value of component `i` at node `J`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows (components of `c`) and columns (`test%nns`)
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_3
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a matrix load on an element
!
! Returns the element force vector for a matrix load `c`.
! The result is a rank-3 array.
! Its first two indices run over the components of `c`.
!
! Formula:
!   $$ F(i,j,I)=\int_{\Omega}c_{ij}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector4(test, c, crank) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix load
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank tag; selects the matrix form
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! force vector of shape `(dim1, dim2, test%nns)`.
    !! The first two indices are the components of `c`.
    !! The third index is the node.
  END FUNCTION ForceVector4
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a matrix load on an element
!
! Computes the element force vector for a matrix load `c`.
! It writes the result into `ans(1:dim1, 1:dim2, 1:dim3)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Changes:
!   - 2026-12-11: The load `c` can have more than 3 rows or columns
!
! Formula:
!   $$ F(i,j,I)=\int_{\Omega}c_{ij}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
! - [test 4](|base|ForceVector/examples/ForceVector__test_4.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_4(test, c, crank, ans, dim1, dim2, dim3, &
                                  scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix load
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank tag; selects the matrix form
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! force vector.
    !! The first two indices are the components of `c`.
    !! The third index is the node.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! sizes written: the two sizes of `c` and `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_4
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a product of two scalar loads
!
! Returns the element force vector for the product of two scalar
! loads, `c1` and `c2`.
! The vector has one entry for each node of the element.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c_{1}c_{2}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector5(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! force vector, `SIZE(ans) = test%nns`
  END FUNCTION ForceVector5
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a product of two scalar loads
!
! Computes the element force vector for the product of two scalar
! loads, `c1` and `c2`.
! It writes the result into `ans(1:tsize)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c_{1}c_{2}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_5(test, c1, c1rank, c2, c2rank, ans, &
                                  tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_5
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a scalar load times a vector load
!
! Returns the element force vector for the product of a scalar load `c1`
! and a vector load `c2`.
! The result has one row for each component of `c2`.
! It has one column for each node of the element.
!
! Formula:
!   $$ F_{iI}=\int_{\Omega}c_{1}c_{2i}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector6(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! force vector, `ans(i, I)` is component `i` at node `I`.
    !! The shape is the number of components of `c2` by `test%nns`.
  END FUNCTION ForceVector6
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a scalar load times a vector load
!
! Computes the element force vector for the product of a scalar load
! `c1` and a vector load `c2`.
! It writes the result into `ans(1:nrow, 1:ncol)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{iI}=\int_{\Omega}c_{1}c_{2i}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
! - [test 4](|base|ForceVector/examples/ForceVector__test_4.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_6(test, c1, c1rank, c2, c2rank, ans, &
                                  nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! force vector, `ans(i, I)` is component `i` at node `I`.
    !! The shape must be at least `nrow` by `ncol`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, the number of components of `c2`;
    !! number of columns written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_6
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a scalar load times a matrix load
!
! Returns the element force vector for the product of a scalar load `c1`
! and a matrix load `c2`.
! The first two dimensions of the result follow the shape of `c2`.
! The third dimension runs over the nodes of the element.
!
! Formula:
!   $$ F_{ijI}=\int_{\Omega}c_{1}c_{2ij}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector7(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! force vector, `ans(i, j, I)` is entry `(i, j)` at node `I`.
    !! The third dimension is `test%nns`.
  END FUNCTION ForceVector7
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a scalar load times a matrix load
!
! Computes the element force vector for the product of a scalar load
! `c1` and a matrix load `c2`.
! It writes the result into `ans(1:dim1, 1:dim2, 1:dim3)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{ijI}=\int_{\Omega}c_{1}c_{2ij}N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
! - [test 4](|base|ForceVector/examples/ForceVector__test_4.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_7(test, c1, c1rank, c2, c2rank, ans, &
                                  dim1, dim2, dim3, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix load
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! force vector, `ans(i, j, I)` is entry `(i, j)` at node `I`.
    !! Each dimension must be at least `dim1`, `dim2`, `dim3`.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of rows of `c2`, number of columns of `c2`, and number of
    !! nodes (equal to `test%nns`)
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_7
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Returns the force vector of a load given at quadrature points
!
! Returns the element force vector for a scalar load `c`.
! You pass the load as its values at the quadrature points.
! The vector has one entry for each node of the element.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector_test_1.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector
  MODULE FUNCTION ForceVector8(test, c) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    REAL(DFP), INTENT(IN) :: c(:)
    !! load at the quadrature points, `SIZE(c) >= test%nips`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! force vector, `SIZE(ans) = test%nns`
  END FUNCTION ForceVector8
END INTERFACE ForceVector

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a load given at quadrature points
!
! Computes the element force vector for a scalar load `c`.
! You pass the load as its values at the quadrature points.
! It writes the result into `ans(1:tsize)`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVector__test_1.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_8(test, c, ans, tsize, scale, &
                                  addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    REAL(DFP), INTENT(IN) :: c(:)
    !! load at the quadrature points, `SIZE(c) >= test%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVector_8
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector from shape function arrays
!
! Computes the element force vector for a scalar load `c` given at the
! quadrature points.
! This form takes the shape function arrays directly, not an
! `ElemshapeData_` object.
! It writes the result into `ans(1:tsize)` and always overwrites `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 2](|base|ForceVector/examples/ForceVector__test_2.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_9( &
    N, js, ws, thickness, nns, nips, c, ans, tsize)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions, `N(I, ip)` is node `I` at quadrature point `ip`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! quadrature weights
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! thickness at the quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
    REAL(DFP), INTENT(IN) :: c(:)
    !! load at the quadrature points
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `nns`
  END SUBROUTINE ForceVector_9
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector from shape function arrays, with
!   optional skipping of vertex shape functions
!
! Computes the element force vector for a scalar load `c` given at the
! quadrature points.
! It writes the result into `ans(1:tsize)` and always overwrites `ans`.
!
! If `skipVertices` is false, it computes the full vector and
! `tsize` is `nns`.
!
! If `skipVertices` is true, it leaves out the first `tVertices` shape
! functions.
! Then `tsize` is `nns - tVertices`, and `ans(1)` belongs to node
! `tVertices + 1`.
! If `nns` is not larger than `tVertices`, it sets `tsize` to 0.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 2](|base|ForceVector/examples/ForceVector__test_2.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_10( &
    N, js, ws, thickness, nns, nips, c, skipVertices, tVertices, ans, tsize)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions, `N(I, ip)` is node `I` at quadrature point `ip`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! quadrature weights
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! thickness at the quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
    REAL(DFP), INTENT(IN) :: c(:)
    !! load at the quadrature points
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, leave out the first `tVertices` shape functions
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! number of vertices; used only if `skipVertices` is true
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written
  END SUBROUTINE ForceVector_10
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the space-time force vector from shape function arrays
!
! Computes the space-time element force vector for a scalar load `c`.
! You pass the load at the space and time quadrature points.
! It writes the result into `ans(1:tsize)` in DOF format.
! It always overwrites `ans`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 3](|base|ForceVector/examples/ForceVector__test_3.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_11( &
    spaceN, timeN, js, ws, jt, wt, spaceThickness, timeThickness, nns, nnt, &
    nips, nipt, c, ans, tsize)
    REAL(DFP), INTENT(IN) :: spaceN(:, :), js(:), ws(:), spaceThickness(:)
    !! space shape functions `spaceN(I, ips)`, Jacobian `js`, weights
    !! `ws` and thickness `spaceThickness` at the space quadrature points
    REAL(DFP), INTENT(IN) :: timeN(:, :), jt(:), wt(:), timeThickness(:)
    !! time shape functions `timeN(I, ipt)`, Jacobian `jt`, weights
    !! `wt` and thickness `timeThickness` at the time quadrature points
    INTEGER(I4B), INTENT(IN) :: nns, nips, nnt, nipt
    !! number of space nodes, space quadrature points, time nodes and
    !! time quadrature points
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! load, `c(ips, ipt)` is the value at space point `ips` and time
    !! point `ipt`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector in DOF format, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `nns * nnt`
  END SUBROUTINE ForceVector_11
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the space-time force vector, with optional skipping of
!   vertex shape functions
!
! Computes the space-time element force vector for a scalar load `c`.
! You pass the load at the space and time quadrature points.
! It writes the result into `ans(1:tsize)` in DOF format.
! It always overwrites `ans`.
!
! If `skipVertices` is false, it computes the full vector and
! `tsize` is `nns * nnt`.
!
! If `skipVertices` is true, it leaves out the first `tSpaceVertices`
! space shape functions and the first `tTimeVertices` time shape
! functions.
! Then `tsize` is `(nns - tSpaceVertices) * (nnt - tTimeVertices)`.
! If `nns` is not larger than `tSpaceVertices`, or `nnt` is not larger
! than `tTimeVertices`, it sets `tsize` to 0.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}c N^{I}d\Omega $$
!
! Examples
!
! - [test 3](|base|ForceVector/examples/ForceVector__test_3.F90)
!
! See also: [[ForceVector]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_12( &
    spaceN, timeN, js, ws, jt, wt, spaceThickness, timeThickness, nns, nnt, &
    nips, nipt, c, skipVertices, tSpaceVertices, tTimeVertices, ans, tsize)
    REAL(DFP), INTENT(IN) :: spaceN(:, :), js(:), ws(:), spaceThickness(:)
    !! space shape functions `spaceN(I, ips)`, Jacobian `js`, weights
    !! `ws` and thickness `spaceThickness` at the space quadrature points
    REAL(DFP), INTENT(IN) :: timeN(:, :), jt(:), wt(:), timeThickness(:)
    !! time shape functions `timeN(I, ipt)`, Jacobian `jt`, weights
    !! `wt` and thickness `timeThickness` at the time quadrature points
    INTEGER(I4B), INTENT(IN) :: nns, nips, nnt, nipt
    !! number of space nodes, space quadrature points, time nodes and
    !! time quadrature points
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! load, `c(ips, ipt)` is the value at space point `ips` and time
    !! point `ipt`
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, leave out the vertex shape functions
    INTEGER(I4B), INTENT(IN) :: tSpaceVertices, tTimeVertices
    !! number of space and time vertices; used only if `skipVertices`
    !! is true
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector in DOF format, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written
  END SUBROUTINE ForceVector_12
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a unit load from shape function
!   arrays
!
! Computes the element force vector for a unit load.
! This form takes the shape function arrays directly, not an
! `ElemshapeData_` object.
! It writes the result into `ans(1:tsize)` and always overwrites `ans`.
! The value of `tsize` is `nns`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 2](|base|ForceVector/examples/ForceVector__test_2.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_13( &
    N, js, ws, thickness, nns, nips, ans, tsize)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions, `N(I, ip)` is node `I` at quadrature point `ip`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! quadrature weights
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! thickness at the quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `nns`
  END SUBROUTINE ForceVector_13
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a unit load from shape function
!   arrays, with optional skipping of vertex shape functions
!
! Computes the element force vector for a unit load.
! It writes the result into `ans(1:tsize)` and always overwrites `ans`.
!
! If `skipVertices` is false, it computes the full vector and
! `tsize` is `nns`.
!
! If `skipVertices` is true, it leaves out the first `tVertices` shape
! functions.
! Then `tsize` is `nns - tVertices`, and `ans(1)` belongs to node
! `tVertices + 1`.
! If `nns` is not larger than `tVertices`, it sets `tsize` to 0.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 2](|base|ForceVector/examples/ForceVector__test_2.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_14( &
    N, js, ws, thickness, nns, nips, skipVertices, tVertices, ans, tsize)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! shape functions, `N(I, ip)` is node `I` at quadrature point `ip`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! quadrature weights
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! thickness at the quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of quadrature points
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, leave out the first `tVertices` shape functions
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! number of vertices; used only if `skipVertices` is true
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written
  END SUBROUTINE ForceVector_14
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the space-time force vector of a unit load
!
! Computes the space-time element force vector for a unit load.
! It writes the result into `ans(1:tsize)` in DOF format.
! It always overwrites `ans`.
! The value of `tsize` is `nns * nnt`.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 3](|base|ForceVector/examples/ForceVector__test_3.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_15( &
    spaceN, timeN, js, ws, jt, wt, spaceThickness, timeThickness, nns, nnt, &
    nips, nipt, ans, tsize)
    REAL(DFP), INTENT(IN) :: spaceN(:, :)
    !! space shape functions, `spaceN(I, ips)` is node `I` at space
    !! quadrature point `ips`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the space quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! weights of the space quadrature points
    REAL(DFP), INTENT(IN) :: spaceThickness(:)
    !! thickness at the space quadrature points
    REAL(DFP), INTENT(IN) :: timeN(:, :)
    !! time shape functions, `timeN(I, ipt)` is node `I` at time
    !! quadrature point `ipt`
    REAL(DFP), INTENT(IN) :: jt(:)
    !! Jacobian at the time quadrature points
    REAL(DFP), INTENT(IN) :: wt(:)
    !! weights of the time quadrature points
    REAL(DFP), INTENT(IN) :: timeThickness(:)
    !! thickness at the time quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of space nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of space quadrature points
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes
    INTEGER(I4B), INTENT(IN) :: nipt
    !! number of time quadrature points
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector in DOF format, `SIZE(ans)` must be at least `nns * nnt`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `nns * nnt`
  END SUBROUTINE ForceVector_15
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                               ForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the space-time force vector of a unit load, with
!   optional skipping of vertex shape functions
!
! Computes the space-time element force vector for a unit load.
! It writes the result into `ans(1:tsize)` in DOF format.
! It always overwrites `ans`.
!
! If `skipVertices` is false, it computes the full vector and
! `tsize` is `nns * nnt`.
!
! If `skipVertices` is true, it leaves out the first `tSpaceVertices`
! space shape functions and the first `tTimeVertices` time shape
! functions.
! Then `tsize` is `(nns - tSpaceVertices) * (nnt - tTimeVertices)`.
! If `nns` is not larger than `tSpaceVertices`, or `nnt` is not larger
! than `tTimeVertices`, it sets `tsize` to 0.
!
! Formula:
!   $$ F_{I}=\int_{\Omega}N^{I}d\Omega $$
!
! Examples
!
! - [test 3](|base|ForceVector/examples/ForceVector__test_3.F90)
!
! See also: [[ForceVector_]]

INTERFACE ForceVector_
  MODULE SUBROUTINE ForceVector_16( &
    spaceN, timeN, js, ws, jt, wt, spaceThickness, timeThickness, nns, nnt, &
    nips, nipt, skipVertices, tSpaceVertices, tTimeVertices, ans, tsize)
    REAL(DFP), INTENT(IN) :: spaceN(:, :)
    !! space shape functions, `spaceN(I, ips)` is node `I` at space
    !! quadrature point `ips`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian at the space quadrature points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! weights of the space quadrature points
    REAL(DFP), INTENT(IN) :: spaceThickness(:)
    !! thickness at the space quadrature points
    REAL(DFP), INTENT(IN) :: timeN(:, :)
    !! time shape functions, `timeN(I, ipt)` is node `I` at time
    !! quadrature point `ipt`
    REAL(DFP), INTENT(IN) :: jt(:)
    !! Jacobian at the time quadrature points
    REAL(DFP), INTENT(IN) :: wt(:)
    !! weights of the time quadrature points
    REAL(DFP), INTENT(IN) :: timeThickness(:)
    !! thickness at the time quadrature points
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of space nodes
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of space quadrature points
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes
    INTEGER(I4B), INTENT(IN) :: nipt
    !! number of time quadrature points
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, leave out the vertex shape functions
    INTEGER(I4B), INTENT(IN) :: tSpaceVertices
    !! number of space vertices; used only if `skipVertices` is true
    INTEGER(I4B), INTENT(IN) :: tTimeVertices
    !! number of time vertices; used only if `skipVertices` is true
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector in DOF format, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written
  END SUBROUTINE ForceVector_16
END INTERFACE ForceVector_

!----------------------------------------------------------------------------
!                                                         GravityForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the force vector of a gravity load on an element
!
! Computes the element force vector of a gravity load.
! At each quadrature point, it multiplies the matrix `c` by `gravity`.
! It then integrates the result against the gradient of the shape
! functions.
! Fluid properties such as density and viscosity are not applied.
! Include them in `c` or in `scale`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! @note
! If `c` has fewer rows than `test%nsd`, the missing rows count as zero.
! If `gravity` has fewer entries than `c` has columns, the missing
! entries count as zero.
! @endnote
!
! Changes:
!   - 2026-12-11: Missing rows of `c` and entries of `gravity` count as
!     zero
!
! Formula:
!   $$ F_{I}=s \int_{\Omega} \frac{\partial N^{I}}{\partial x_{i}}
!   c_{ij} g_{j} d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/GravityForceVector__test_1.F90)
! - [test 2](|base|ForceVector/examples/GravityForceVector__test_2.F90)

INTERFACE GravityForceVector_
  MODULE SUBROUTINE GravityForceVector_1( &
    test, c, crank, gravity, ans, tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix coefficient, for example permeability divided by viscosity
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank of `c`, selects the matrix variable
    REAL(DFP), INTENT(IN) :: gravity(:)
    !! gravity vector `g`, one entry for each column of `c`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE GravityForceVector_1
END INTERFACE GravityForceVector_

!----------------------------------------------------------------------------
!                                                       InternalForceVector_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Computes the internal force vector of a solid mechanics element
!
! Computes the internal (nodal) force vector of an element.
! The input is the stress at the quadrature points.
!
! `stress(:, ips)` is the stress at quadrature point `ips`.
! It is a Voigt vector of tensor components, with no factor 2 on the
! shear terms.
! The order is `[11]` in 1D, `[11, 22, 12]` in 2D and
! `[11, 22, 33, 12, 23, 13]` in 3D.
! This is the same order as in [[StiffnessMatrix_]].
!
! `ans(I, i)` is the force of node `I` in direction `i`.
! Thus `nrow` is `test%nns` and `ncol` is `test%nsd`.
! This is the layout of `storageFormatDOF` in `VectorField_`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! @note
! In 2D, reduce a 3D stress vector to `[11, 22, 12]` first.
! The axisymmetric form is not supported.
! @endnote
!
! Formula:
!   $$ F_{Ii} = s \int_{\Omega} \frac{\partial N^I}{\partial x_j}
!   \sigma_{ij} d\Omega $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/InternalForceVector_test_1.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE InternalForceVector_
  MODULE PURE SUBROUTINE InternalForceVector_1(test, stress, ans, nrow, &
                                               ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function, with `test%nns` nodes
    !! and `test%nips` quadrature points
    REAL(DFP), INTENT(IN) :: stress(:, :)
    !! Voigt stress at the quadrature points, `stress(:, ips)` is the
    !! vector at point `ips`. Its length must be at least
    !! `nsd * (nsd + 1) / 2`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! internal force, the size must be at least `(test%nns, test%nsd)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `ans`, equal to `test%nns`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `ans`, equal to `test%nsd`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE InternalForceVector_1
END INTERFACE InternalForceVector_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ForceVector_Method

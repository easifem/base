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

MODULE ForceVectorNormal_Method
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a constant vector load
!
! Computes the force vector of the load `c . n`.
! Here `c` is a constant vector.
! The normal `n` comes from `test%normal`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} \mathbf{c} \cdot \mathbf{n} d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_1( &
    test, c, ans, tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    REAL(DFP), INTENT(IN) :: c(:)
    !! constant vector load, `SIZE(c) >= test%nsd`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_1
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a vector load given as a
!   finite element variable
!
! Computes the force vector of the load `c . n`.
! Here `c` is a vector finite element variable.
! The normal `n` comes from `test%normal`.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} \mathbf{c} \cdot \mathbf{n} d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_2(test, c, crank, ans, tsize, &
                                        scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector load
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, selects the vector variable
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_2
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a scalar variable times a
!   constant vector load
!
! Computes the element force vector of the normal component of a
! constant vector `c2`, multiplied by a scalar load `c1`.
! The normal vector comes from `test%normal`.
! The load `c1` is a finite element variable.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} c_{1} \mathbf{c}_{2} \cdot \mathbf{n}
!   d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_3(test, c1, c1rank, c2, ans, tsize, &
                                        scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, selects the scalar variable
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector load, `SIZE(c2) >= test%nsd`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_3
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a scalar times a vector
!   load, both as finite element variables
!
! Computes the element force vector of the normal component of a
! vector load `c2`, multiplied by a scalar load `c1`.
! The normal vector comes from `test%normal`.
! Both loads are finite element variables.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} c_{1} \mathbf{c}_{2} \cdot \mathbf{n}
!   d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_4(test, c1, c1rank, c2, c2rank, ans, &
                                        tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar load `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, selects the scalar variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector load `c2`
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, selects the vector variable
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_4
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a matrix load times a
!   constant vector
!
! Computes the element force vector of the normal component of the
! product of a matrix load `c1` and a constant vector `c2`.
! The normal vector comes from `test%normal`.
! The load `c1` is a finite element variable.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! @note
! The dot product uses the first `test%nsd` components.
! Extra rows of `c1` have no effect, and missing rows count as zero.
! @endnote
!
! Changes:
!   - 2026-12-11: The dot product uses `test%nsd` components
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} (\mathbf{K} \mathbf{c}_{2})
!   \cdot \mathbf{n} d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
! - [test 2](|base|ForceVector/examples/ForceVectorNormal__test_2.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_5( &
    test, c1, c1rank, c2, ans, tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix load `c1`, the matrix `K` in the formula
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, selects the matrix variable
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector load, `SIZE(c2)` must match the columns of `K`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_5
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!                                                         ForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Computes the normal force vector of a matrix load times a
!   vector load, both as finite element variables
!
! Computes the element force vector of the normal component of the
! product of a matrix load `c1` and a vector load `c2`.
! The normal vector comes from `test%normal`.
! Both loads are finite element variables.
!
! By default, it overwrites `ans`.
! If `addContribution` is true, it adds the result to `ans`.
!
! Formula:
!   $$ F_{I}=s \int_{\Gamma} N^{I} (\mathbf{K} \mathbf{c}_{2})
!   \cdot \mathbf{n} d\Gamma $$
!
! Examples
!
! - [test 1](|base|ForceVector/examples/ForceVectorNormal__test_1.F90)
!
! See also: [[ForceVectorNormal_]]

INTERFACE ForceVectorNormal_
  MODULE SUBROUTINE ForceVectorNormal_6( &
    test, c1, c1rank, c2, c2rank, ans, tsize, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data at the quadrature points, with the normal
    !! vector `test%normal`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix load `c1`, the matrix `K` in the formula
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, selects the matrix variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector load `c2`
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, selects the vector variable
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! force vector, `SIZE(ans)` must be at least `test%nns`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `test%nns`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor `s` that multiplies the result, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add the result to `ans`; default false
  END SUBROUTINE ForceVectorNormal_6
END INTERFACE ForceVectorNormal_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ForceVectorNormal_Method

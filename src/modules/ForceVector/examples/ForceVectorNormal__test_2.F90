!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ForceVectorNormal_ with a matrix that is not nsd x nsd
!
! The dot product with the normal uses the first nsd components only.
!
! The facet is a linear line element of length 2 with one quadrature
! point at the center, so int N_I = 1 and F_I = (k c) . n.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVectorNormal_Method, ONLY: ForceVectorNormal_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: kmat
REAL(DFP) :: ans(2), mat2(2, 2), mat3(3, 3)
INTEGER(I4B) :: tsize, ii

CALL FacetElement(elemsd)
mat2 = 0.0_DFP
mat3 = 0.0_DFP
DO ii = 1, 2
  mat2(ii, ii) = 1.0_DFP
END DO
DO ii = 1, 3
  mat3(ii, ii) = 1.0_DFP
END DO

! Test 1: nsd = 2 and a 3x3 identity matrix, (k c) . n = 7
! The third entry of the normal is not part of the 2D normal
elemsd%nsd = 2
elemsd%normal(:, 1) = [0.0_DFP, 1.0_DFP, 100.0_DFP]
kmat = QuadratureVariable(mat3, Matrix, Constant)
CALL ForceVectorNormal_(test=elemsd, c1=kmat, c1rank=Matrix, &
                        c2=[5.0_DFP, 7.0_DFP, 9.0_DFP], ans=ans, &
                        tsize=tsize)
CALL OK(tsize .EQ. 2, "3x3 k, nsd 2: tsize = nns")
CALL OK(ALL(ABS(ans - 7.0_DFP) .LT. tol), &
        "3x3 k, nsd 2: the third row has no effect")

! Test 2: nsd = 3 and a 2x2 identity matrix, n = (0.6, 0, 0.8)
elemsd%nsd = 3
elemsd%normal(:, 1) = [0.6_DFP, 0.0_DFP, 0.8_DFP]
kmat = QuadratureVariable(mat2, Matrix, Constant)
CALL ForceVectorNormal_(test=elemsd, c1=kmat, c1rank=Matrix, &
                        c2=[5.0_DFP, 7.0_DFP], ans=ans, tsize=tsize)
CALL OK(ALL(ABS(ans - 3.0_DFP) .LT. tol), &
        "2x2 k, nsd 3: the missing row counts as zero")

CONTAINS

! Linear facet of length 2 with a 1-point Gauss rule, normal not set
SUBROUTINE FacetElement(esd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd

  esd%xidim = 1
  esd%nns = 2
  esd%nips = 1
  ALLOCATE (esd%N(2, 1), esd%ws(1), esd%js(1), esd%thickness(1), &
            esd%normal(3, 1))
  esd%N = 0.5_DFP
  esd%ws = 2.0_DFP
  esd%js = 1.0_DFP
  esd%thickness = 1.0_DFP
END SUBROUTINE FacetElement

END PROGRAM main

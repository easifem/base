!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ForceVector_ with vector and matrix loads larger than 3
!
! The element is a linear line element of length 2 with one quadrature
! point at the center, so int N_I = 1. For constant loads the entry of
! each node is the load itself, times c1 = 2 where there is a scalar.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVector_Method, ONLY: ForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: cscalar, cvec, cmat
REAL(DFP) :: vec(6), mat(6, 4), ans2(6, 2), ans3(6, 4, 2)
INTEGER(I4B) :: ii, jj, nrow, ncol, dim1, dim2, dim3

CALL LineElement(elemsd)
DO ii = 1, 6
  vec(ii) = REAL(ii, DFP)
  DO jj = 1, 4
    mat(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO
cscalar = QuadratureVariable(2.0_DFP, Scalar, Constant)
cvec = QuadratureVariable(vec, Vector, Constant)
cmat = QuadratureVariable(mat, Matrix, Constant)

! Test 1: vector load with 6 components
CALL ForceVector_(test=elemsd, c=cvec, crank=Vector, ans=ans2, nrow=nrow, &
                  ncol=ncol)
CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 2, "vector: shape is (6, 2)")
CALL OK(ALL(ABS(ans2 - SPREAD(vec, 2, 2)) .LT. tol), "vector: values")

! Test 2: 6x4 matrix load
CALL ForceVector_(test=elemsd, c=cmat, crank=Matrix, ans=ans3, dim1=dim1, &
                  dim2=dim2, dim3=dim3)
CALL OK(dim1 .EQ. 6 .AND. dim2 .EQ. 4 .AND. dim3 .EQ. 2, &
        "matrix: shape is (6, 4, 2)")
CALL OK(ALL(ABS(ans3 - SPREAD(mat, 3, 2)) .LT. tol), "matrix: values")

! Test 3: scalar load times a vector load with 6 components
CALL ForceVector_(test=elemsd, c1=cscalar, c1rank=Scalar, c2=cvec, &
                  c2rank=Vector, ans=ans2, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 2, "scalar, vector: shape is (6, 2)")
CALL OK(ALL(ABS(ans2 - 2.0_DFP * SPREAD(vec, 2, 2)) .LT. tol), &
        "scalar, vector: values")

! Test 4: scalar load times a 6x4 matrix load
CALL ForceVector_(test=elemsd, c1=cscalar, c1rank=Scalar, c2=cmat, &
                  c2rank=Matrix, ans=ans3, dim1=dim1, dim2=dim2, dim3=dim3)
CALL OK(dim1 .EQ. 6 .AND. dim2 .EQ. 4 .AND. dim3 .EQ. 2, &
        "scalar, matrix: shape is (6, 4, 2)")
CALL OK(ALL(ABS(ans3 - 2.0_DFP * SPREAD(mat, 3, 2)) .LT. tol), &
        "scalar, matrix: values")

CONTAINS

! Linear line element of length 2 with a 1-point Gauss rule
SUBROUTINE LineElement(esd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd

  esd%nsd = 1
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 1
  ALLOCATE (esd%N(2, 1), esd%ws(1), esd%js(1), esd%thickness(1))
  esd%N = 0.5_DFP
  esd%ws = 2.0_DFP
  esd%js = 1.0_DFP
  esd%thickness = 1.0_DFP
END SUBROUTINE LineElement

END PROGRAM main

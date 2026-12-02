!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ForceVector functions with scalar, vector and matrix data
!
! The element is a linear line element on [0, 2] built by hand with a
! 2-point Gauss rule. Then int N_I = [1, 1], and for the nodal scalar
! c = [2, 4] the integral int c N_I is M c = [8/3, 10/3], where
! M = 1/3 [2 1; 1 2] is the mass matrix.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVector_Method, ONLY: ForceVector
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: fc(2) = [8.0_DFP, 10.0_DFP] / 3.0_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: cnodal, cconst, cvec, cmat
REAL(DFP) :: vec(2), mat(2, 2)

CALL LineElement(2.0_DFP, elemsd)
vec = [1.0_DFP, 2.0_DFP]
mat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
cnodal = NodalVariable([2.0_DFP, 4.0_DFP], Scalar, Space)
cconst = QuadratureVariable(3.0_DFP, Scalar, Constant)
cvec = QuadratureVariable(vec, Vector, Constant)
cmat = QuadratureVariable(mat, Matrix, Constant)

! Test 1: F_I = int N_I
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)

  ans = ForceVector(test=elemsd)
  CALL OK(SIZE(ans) .EQ. 2, "no coefficient: size is nns")
  CALL OK(ALL(ABS(ans - 1.0_DFP) .LT. tol), "no coefficient: int N")
END BLOCK

! Test 2: F_I = int c N_I, c scalar FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)

  ans = ForceVector(test=elemsd, c=cnodal, crank=Scalar)
  CALL OK(ALL(ABS(ans - fc) .LT. tol), "scalar c: M c")
END BLOCK

! Test 3: F(i, I) = int c_i N_I, c vector FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = ForceVector(test=elemsd, c=cvec, crank=Vector)
  CALL OK(SIZE(ans, 1) .EQ. 2 .AND. SIZE(ans, 2) .EQ. 2, &
          "vector c: shape is (ncomp, nns)")
  CALL OK(ALL(ABS(ans(:, 1) - vec) .LT. tol) .AND. &
          ALL(ABS(ans(:, 2) - vec) .LT. tol), "vector c: c_i int N_I")
END BLOCK

! Test 4: F(i, j, I) = int c_ij N_I, c matrix FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  ans = ForceVector(test=elemsd, c=cmat, crank=Matrix)
  CALL OK(SIZE(ans, 3) .EQ. 2, "matrix c: third dim is nns")
  CALL OK(ALL(ABS(ans(:, :, 1) - mat) .LT. tol) .AND. &
          ALL(ABS(ans(:, :, 2) - mat) .LT. tol), "matrix c: c_ij int N_I")
END BLOCK

! Test 5: F_I = int c1 c2 N_I, two scalars
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)

  ans = ForceVector(test=elemsd, c1=cconst, c1rank=Scalar, c2=cnodal, &
                    c2rank=Scalar)
  CALL OK(ALL(ABS(ans - 3.0_DFP * fc) .LT. tol), "c1 c2: 3 M c")
END BLOCK

! Test 6: F(i, I) = int c1 c2_i N_I, scalar times vector
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = ForceVector(test=elemsd, c1=cconst, c1rank=Scalar, c2=cvec, &
                    c2rank=Vector)
  CALL OK(ALL(ABS(ans(:, 1) - 3.0_DFP * vec) .LT. tol) .AND. &
          ALL(ABS(ans(:, 2) - 3.0_DFP * vec) .LT. tol), &
          "c1 c2_i: 3 c_i int N_I")
END BLOCK

! Test 7: F(i, j, I) = int c1 c2_ij N_I, scalar times matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  ans = ForceVector(test=elemsd, c1=cconst, c1rank=Scalar, c2=cmat, &
                    c2rank=Matrix)
  CALL OK(ALL(ABS(ans(:, :, 2) - 3.0_DFP * mat) .LT. tol), &
          "c1 c2_ij: 3 c_ij int N_I")
END BLOCK

! Test 8: F_I = int c N_I, c given at quadrature points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  REAL(DFP) :: cq(2)

  ! c = 2 N_1 + 4 N_2 at the two quadrature points
  cq = MATMUL([2.0_DFP, 4.0_DFP], elemsd%N)
  ans = ForceVector(test=elemsd, c=cq)
  CALL OK(ALL(ABS(ans - fc) .LT. tol), "c at points: M c")
END BLOCK

CONTAINS

! Linear line element [0, elen] with a 2-point Gauss rule
SUBROUTINE LineElement(elen, esd)
  REAL(DFP), INTENT(IN) :: elen
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 1
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 2
  ALLOCATE (esd%N(2, 2), esd%ws(2), esd%js(2), esd%thickness(2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
  END DO
END SUBROUTINE LineElement

END PROGRAM main

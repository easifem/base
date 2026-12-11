!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: DiffusionMatrix_ with opt sets the off-diagonal blocks to zero
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! K has size 9 x 9 and is full of ones before each call. With opt = 2
! the result is the 8 x 8 matrix [A, 0; 0, A]. The last row and the last
! column of K must not change.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: rho = 2.5_DFP
REAL(DFP), PARAMETER :: v(2) = [0.6_DFP, -0.3_DFP]
REAL(DFP), PARAMETER :: B(2, 2) = RESHAPE([2.0_DFP, 0.3_DFP, 0.5_DFP, &
                                           1.5_DFP], [2, 2])
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: rhovar, vvar, Bvar
REAL(DFP) :: K(9, 9), c1bar(4), c2bar(4)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
rhovar = QuadratureVariable(rho, Scalar, Constant)
vvar = QuadratureVariable(v, Vector, Constant)
Bvar = QuadratureVariable(B, Matrix, Constant)

! Test 1: no coefficient
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, ans=K, nrow=nrow, &
                      ncol=ncol, opt=2)
CALL CheckBlocks("no coefficient")

! Test 2: scalar coefficient
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=rhovar, krank=Scalar, &
                      ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("scalar")

! Test 3: vector coefficient
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=vvar, krank=Vector, &
                      c1bar=c1bar, c2bar=c2bar, ans=K, nrow=nrow, &
                      ncol=ncol, opt=2)
CALL CheckBlocks("vector")

! Test 4: matrix coefficient
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=Bvar, krank=Matrix, &
                      ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("matrix")

! Test 5: two scalar coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=rhovar, &
                      c1rank=Scalar, c2rank=Scalar, ans=K, nrow=nrow, &
                      ncol=ncol, opt=2)
CALL CheckBlocks("scalar, scalar")

! Test 6: scalar and vector coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=vvar, &
                      c1rank=Scalar, c2rank=Vector, c1bar=c1bar, &
                      c2bar=c2bar, ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("scalar, vector")

! Test 7: scalar and matrix coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=Bvar, &
                      c1rank=Scalar, c2rank=Matrix, ans=K, nrow=nrow, &
                      ncol=ncol, opt=2)
CALL CheckBlocks("scalar, matrix")

! Test 8: two vector coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=vvar, c2=vvar, &
                      c1rank=Vector, c2rank=Vector, c1bar=c1bar, &
                      c2bar=c2bar, ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("vector, vector")

! Test 9: vector and matrix coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=vvar, c2=Bvar, &
                      c1rank=Vector, c2rank=Matrix, c1bar=c1bar, &
                      c2bar=c2bar, ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("vector, matrix")

! Test 10: matrix and vector coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=Bvar, c2=vvar, &
                      c1rank=Matrix, c2rank=Vector, c1bar=c1bar, &
                      c2bar=c2bar, ans=K, nrow=nrow, ncol=ncol, opt=2)
CALL CheckBlocks("matrix, vector")

! Test 11: two matrix coefficients
K = 1.0_DFP
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=Bvar, c2=Bvar, &
                      c1rank=Matrix, c2rank=Matrix, ans=K, nrow=nrow, &
                      ncol=ncol, opt=2)
CALL CheckBlocks("matrix, matrix")

CONTAINS

! Checks that K is [A, 0; 0, A] in its first 8 rows and columns
SUBROUTINE CheckBlocks(label)
  CHARACTER(*), INTENT(IN) :: label
  LOGICAL(LGT) :: isok

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, label//": nrow = ncol = 8")

  isok = MAXVAL(ABS(K(1:4, 5:8))) .LE. tol .AND. &
         MAXVAL(ABS(K(5:8, 1:4))) .LE. tol
  CALL OK(isok, label//": off-diagonal blocks are 0")

  isok = MAXVAL(ABS(K(1:4, 1:4) - K(5:8, 5:8))) .LE. tol .AND. &
         MAXVAL(ABS(K(1:4, 1:4))) .GT. tol
  CALL OK(isok, label//": diagonal blocks are equal and not 0")

  isok = MAXVAL(ABS(K(9, :) - 1.0_DFP)) .LE. tol .AND. &
         MAXVAL(ABS(K(:, 9) - 1.0_DFP)) .LE. tol
  CALL OK(isok, label//": the rest of K is not changed")
END SUBROUTINE CheckBlocks

! Linear box element [0,h1]x[0,h2] with 2-point Gauss rule
SUBROUTINE BoxElement(h, obj)
  REAL(DFP), INTENT(IN) :: h(2)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  REAL(DFP) :: gp(2), xi(2), sgn(2), N0(2)
  INTEGER(I4B) :: ia, ips

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 4
  obj%nips = 4
  ALLOCATE (obj%N(4, 4), obj%dNdXt(4, 2, 4), obj%ws(4), &
            obj%js(4), obj%thickness(4))
  obj%thickness = 1.0_DFP
  obj%ws = 1.0_DFP
  obj%js = PRODUCT(h / 2.0_DFP)

  DO ips = 1, 4
    xi = [gp(MOD(ips - 1, 2) + 1), gp((ips - 1) / 2 + 1)]
    DO ia = 1, 4
      sgn = [REAL(2 * MOD(ia - 1, 2) - 1, DFP), &
             REAL(2 * ((ia - 1) / 2) - 1, DFP)]
      N0 = 0.5_DFP * (1.0_DFP + sgn * xi)
      obj%N(ia, ips) = N0(1) * N0(2)
      obj%dNdXt(ia, 1, ips) = sgn(1) / h(1) * N0(2)
      obj%dNdXt(ia, 2, ips) = sgn(2) / h(2) * N0(1)
    END DO
  END DO
END SUBROUTINE BoxElement

END PROGRAM main

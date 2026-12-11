!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: StiffnessMatrix_ with work and element arrays larger than needed
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! The reference K comes from arrays of the exact size. A larger work
! matrix tempMat, or larger element arrays, must give the same K.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd, bigsd
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, 0_I4B, elemsd)
CALL BoxElement(hbox, 2_I4B, bigsd)

! Test 1: tempMat larger than nns x nns
BLOCK
  REAL(DFP) :: tempMat(9, 9), exactMat(4, 4), K(8, 8), Kref(8, 8)
  REAL(DFP) :: lq(4), mq(4)

  lq = [1.0_DFP, 1.5_DFP, 2.0_DFP, 2.5_DFP]
  mq = [0.5_DFP, 0.6_DFP, 0.8_DFP, 1.1_DFP]
  exactMat = 0.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lq, mu=mq, &
                        tempMat=exactMat, ans=Kref, nrow=nrow, ncol=ncol)

  tempMat = 5.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lq, mu=mq, &
                        tempMat=tempMat, ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, &
          "larger tempMat: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger tempMat: K is correct")
  CALL OK(ALL(tempMat(5:9, :) .EQ. 5.0_DFP) .AND. &
          ALL(tempMat(:, 5:9) .EQ. 5.0_DFP), &
          "larger tempMat: rest of tempMat is not touched")
END BLOCK

! Test 2: element arrays larger than nns and nips, real lambda and mu
BLOCK
  REAL(DFP) :: K(8, 8), Kref(8, 8)

  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=1.3_DFP, &
                        mu=0.7_DFP, ans=Kref, nrow=nrow, ncol=ncol)
  CALL StiffnessMatrix_(test=bigsd, trial=bigsd, lambda=1.3_DFP, &
                        mu=0.7_DFP, ans=K, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger element arrays, real: K is correct")
END BLOCK

! Test 3: element arrays larger than nns and nips, FEVariable values
BLOCK
  TYPE(FEVariable_) :: lam, shear
  REAL(DFP) :: K(8, 8), Kref(8, 8)

  lam = QuadratureVariable(1.3_DFP, Scalar, Constant)
  shear = QuadratureVariable(0.7_DFP, Scalar, Constant)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=1.3_DFP, &
                        mu=0.7_DFP, ans=Kref, nrow=nrow, ncol=ncol)
  CALL StiffnessMatrix_(test=bigsd, trial=bigsd, lambda=lam, mu=shear, &
                        isLambdaYoungsModulus=.FALSE., ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger element arrays, FEVariable: K is correct")
END BLOCK

CONTAINS

! Linear box element [0,h1]x[0,h2] with 2-point Gauss rule.
! The node and point dimensions have npad extra entries.
SUBROUTINE BoxElement(h, npad, obj)
  REAL(DFP), INTENT(IN) :: h(2)
  INTEGER(I4B), INTENT(IN) :: npad
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  REAL(DFP) :: gp(2), xi(2), sgn(2), N0(2)
  INTEGER(I4B) :: ia, ips, n

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  n = 4 + npad
  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 4
  obj%nips = 4
  ALLOCATE (obj%N(n, n), obj%dNdXt(n, 2, n), obj%ws(n), &
            obj%js(n), obj%thickness(n))
  obj%N = 100.0_DFP
  obj%dNdXt = 100.0_DFP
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: MassMatrix_ from element shape data, no allocation
!
! The element is a linear line element on [0, h] built by hand with a
! 2-point Gauss rule, so M = h/6 [2 1; 1 2]. The caller gives ans big
! enough; nrow and ncol return the part that was written.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: mexact(2, 2)

CALL LineElement(h, elemsd)
mexact = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], &
                               [2, 2])

! Test 1: unit density
BLOCK
  REAL(DFP) :: ans(5, 5)
  INTEGER(I4B) :: nrow, ncol

  ans = -1.0_DFP
  CALL MassMatrix_(test=elemsd, trial=elemsd, ans=ans, nrow=nrow, &
                   ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "unit density: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 1:2) - mexact) .LT. tol), &
          "unit density: exact matrix")
  CALL OK(ALL(ABS(ans(3:5, :) + 1.0_DFP) .LT. tol), &
          "unit density: rows after nrow are not changed")
END BLOCK

! Test 2: unit density, opt = 2 diagonal copies
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL MassMatrix_(test=elemsd, trial=elemsd, ans=ans, nrow=nrow, &
                   ncol=ncol, opt=2)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "opt=2: nrow, ncol")
  CALL OK(ALL(ABS(ans(3:4, 3:4) - mexact) .LT. tol) .AND. &
          ALL(ABS(ans(1:2, 3:4)) .LT. tol), "opt=2: block diagonal")
END BLOCK

! Test 3: nodal scalar density rho = [2, 4]
BLOCK
  TYPE(FEVariable_) :: rho
  REAL(DFP) :: ans(2, 2), expected(2, 2)
  INTEGER(I4B) :: nrow, ncol

  rho = NodalVariable([2.0_DFP, 4.0_DFP], Scalar, Space)
  expected = h * RESHAPE([5.0_DFP / 6.0_DFP, 0.5_DFP, 0.5_DFP, &
                          7.0_DFP / 6.0_DFP], [2, 2])
  CALL MassMatrix_(test=elemsd, trial=elemsd, rho=rho, rhorank=Scalar, &
                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "scalar rho: nrow, ncol")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "scalar rho: exact matrix")
END BLOCK

! Test 4: constant matrix density, workspace m4 given by the caller
BLOCK
  TYPE(FEVariable_) :: rho
  REAL(DFP) :: ans(4, 4), m4(2, 2, 2, 2), cmat(2, 2)
  INTEGER(I4B) :: nrow, ncol

  cmat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
  rho = QuadratureVariable(cmat, Matrix, Constant)
  CALL MassMatrix_(test=elemsd, trial=elemsd, rho=rho, rhorank=Matrix, &
                   m4=m4, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "matrix rho: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 3:4) - cmat(1, 2) * mexact) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 1:2) - cmat(2, 1) * mexact) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 3:4) - cmat(2, 2) * mexact) .LT. tol), &
          "matrix rho: block (a, b) = C(a, b) M")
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GravityForceVector_ on a 1D and a 2D element
!
! The routine computes F_I = s int dN_I/dx_i c_ij g_j, where c is a
! matrix FEVariable and g is the gravity vector.
!
! 1D: linear line element on [0, h], dN/dx = [-1, 1] / h, so
! F = c g [-1, 1].
! 2D: bilinear square [0, 1]^2 with a 2x2 Gauss rule. For constant c g
! the force is F_I = (c g) . int grad N_I, and int grad N_I is
! (-1, -1)/2, (1, -1)/2, (-1, 1)/2, (1, 1)/2 for the nodes (0, 0),
! (1, 0), (0, 1), (1, 1).

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVector_Method, ONLY: GravityForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: 1D, c = 3, g = 2, F = 6 [-1, 1]
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  TYPE(FEVariable_) :: c
  REAL(DFP) :: ans(3), cmat(1, 1)
  INTEGER(I4B) :: tsize

  CALL LineElement(2.0_DFP, elemsd)
  cmat = 3.0_DFP
  c = QuadratureVariable(cmat, Matrix, Constant)

  ans = -1.0_DFP
  CALL GravityForceVector_(test=elemsd, c=c, crank=Matrix, &
                           gravity=[2.0_DFP], ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "1D: tsize = nns")
  CALL OK(ALL(ABS(ans(1:2) - [-6.0_DFP, 6.0_DFP]) .LT. tol), &
          "1D: F = c g [-1, 1]")
  CALL OK(ABS(ans(3) + 1.0_DFP) .LT. tol, "1D: ans(3) is not changed")

  CALL GravityForceVector_(test=elemsd, c=c, crank=Matrix, &
                           gravity=[2.0_DFP], ans=ans, tsize=tsize, &
                           scale=-1.0_DFP, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans(1:2)) .LT. tol), "1D: scale -1 cancels ans")
END BLOCK

! Test 2: 2D, c = [1 2; 3 4], g = (0, -1), c g = (-2, -4)
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  TYPE(FEVariable_) :: c
  REAL(DFP) :: ans(4), cmat(2, 2), expected(4)
  INTEGER(I4B) :: tsize

  CALL SquareElement(elemsd)
  cmat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
  c = QuadratureVariable(cmat, Matrix, Constant)
  ! F_I = -2 gx_I - 4 gy_I with int grad N_I from the summary
  expected = [3.0_DFP, 1.0_DFP, -1.0_DFP, -3.0_DFP]

  CALL GravityForceVector_(test=elemsd, c=c, crank=Matrix, &
                           gravity=[0.0_DFP, -1.0_DFP], ans=ans, &
                           tsize=tsize)
  CALL OK(tsize .EQ. 4, "2D: tsize = nns")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "2D: (c g) . int grad N")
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
  ALLOCATE (esd%N(2, 2), esd%dNdXt(2, 1, 2), esd%ws(2), esd%js(2), &
            esd%thickness(2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
    esd%dNdXt(1, 1, ips) = -1.0_DFP / elen
    esd%dNdXt(2, 1, ips) = 1.0_DFP / elen
  END DO
END SUBROUTINE LineElement

! Bilinear square [0, 1]^2 with a 2x2 Gauss rule
! Node order: (0, 0), (1, 0), (0, 1), (1, 1)
SUBROUTINE SquareElement(esd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: gp(2), x, y, sx(4), sy(4)
  INTEGER(I4B) :: ips, ia

  gp = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)
  sx = [0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP]
  sy = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  esd%nsd = 2
  esd%xidim = 2
  esd%nns = 4
  esd%nips = 4
  ALLOCATE (esd%N(4, 4), esd%dNdXt(4, 2, 4), esd%ws(4), esd%js(4), &
            esd%thickness(4))
  ! weight 1 on [-1, 1]^2, Jacobian 1/4 for [0, 1]^2
  esd%ws = 1.0_DFP
  esd%js = 0.25_DFP
  esd%thickness = 1.0_DFP
  DO ips = 1, 4
    x = gp(MOD(ips - 1, 2) + 1)
    y = gp((ips - 1) / 2 + 1)
    DO ia = 1, 4
      esd%N(ia, ips) = Hat(sx(ia), x) * Hat(sy(ia), y)
      esd%dNdXt(ia, 1, ips) = (2.0_DFP * sx(ia) - 1.0_DFP) * Hat(sy(ia), y)
      esd%dNdXt(ia, 2, ips) = Hat(sx(ia), x) * (2.0_DFP * sy(ia) - 1.0_DFP)
    END DO
  END DO
END SUBROUTINE SquareElement

! 1D linear shape function of the node at s (0 or 1), evaluated at t
PURE FUNCTION Hat(s, t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: s, t
  REAL(DFP) :: ans

  ans = s * t + (1.0_DFP - s) * (1.0_DFP - t)
END FUNCTION Hat

END PROGRAM main

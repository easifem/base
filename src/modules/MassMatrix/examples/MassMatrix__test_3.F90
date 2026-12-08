!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Space-time MassMatrix_ in DOF format
!
! Space: linear line element on [0, 2], ms = 1/3 [2 1; 1 2].
! Time: linear element on [0, 1], mt = 1/6 [2 1; 1 2].
! Both use a 2-point Gauss rule. The space-time matrix is the
! Kronecker product: ans((a-1)*nns + I, (b-1)*nns + J) =
! mt(a, b) * ms(I, J), where a, b are time nodes and I, J space nodes.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MassMatrix_Method, ONLY: MassMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: N(2, 2), js(2), ws(2), jt(2), wt(2), one(2), xi(2)
REAL(DFP) :: ms(2, 2), mt(2, 2)
INTEGER(I4B) :: ips

xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
DO ips = 1, 2
  N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
  N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
END DO
ws = 1.0_DFP
wt = 1.0_DFP
js = 1.0_DFP
jt = 0.5_DFP
one = 1.0_DFP
ms = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 3.0_DFP
mt = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP

! Test 1: space-time mass matrix is mt kron ms
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol, aa, bb
  LOGICAL(LGT) :: isok

  CALL MassMatrix_(spaceN=N, spaceM=N, timeN=N, timeM=N, js=js, ws=ws, &
                   jt=jt, wt=wt, spaceThickness=one, timeThickness=one, &
                   nips=2, nns1=2, nns2=2, nipt=2, nnt1=2, nnt2=2, &
                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "space-time: nrow, ncol")

  isok = .TRUE.
  DO bb = 1, 2
    DO aa = 1, 2
      isok = isok .AND. ALL(ABS(ans((aa - 1) * 2 + 1:aa * 2, &
                                    (bb - 1) * 2 + 1:bb * 2) &
                                - mt(aa, bb) * ms) .LT. tol)
    END DO
  END DO
  CALL OK(isok, "space-time: block (a, b) = mt(a, b) ms")
END BLOCK

! Test 2: skipVertices keeps only the non-vertex space and time nodes
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL MassMatrix_(spaceN=N, spaceM=N, timeN=N, timeM=N, js=js, ws=ws, &
                   jt=jt, wt=wt, spaceThickness=one, timeThickness=one, &
                   nips=2, nns1=2, nns2=2, nipt=2, nnt1=2, nnt2=2, &
                   skipVertices=.TRUE., tSpaceVertices=1, &
                   tTimeVertices=1, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 1, "skipVertices: nrow, ncol = 1")
  CALL OK(ABS(ans(1, 1) - mt(2, 2) * ms(2, 2)) .LT. tol, &
          "skipVertices: entry of time node 2, space node 2")

  CALL MassMatrix_(spaceN=N, spaceM=N, timeN=N, timeM=N, js=js, ws=ws, &
                   jt=jt, wt=wt, spaceThickness=one, timeThickness=one, &
                   nips=2, nns1=2, nns2=2, nipt=2, nnt1=2, nnt2=2, &
                   skipVertices=.TRUE., tSpaceVertices=2, &
                   tTimeVertices=1, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "skipVertices: nothing left gives nrow = ncol = 0")

  CALL MassMatrix_(spaceN=N, spaceM=N, timeN=N, timeM=N, js=js, ws=ws, &
                   jt=jt, wt=wt, spaceThickness=one, timeThickness=one, &
                   nips=2, nns1=2, nns2=2, nipt=2, nnt1=2, nnt2=2, &
                   skipVertices=.FALSE., tSpaceVertices=1, &
                   tTimeVertices=1, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. &
          ABS(ans(4, 4) - mt(2, 2) * ms(2, 2)) .LT. tol, &
          "skipVertices false: full matrix")
END BLOCK

END PROGRAM main

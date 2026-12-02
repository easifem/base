!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ForceVector_ from shape function arrays
!
! These overloads take N(I, ips), js, ws and thickness directly. The
! data is a linear line element on [0, 2] with a 2-point Gauss rule,
! so int N_I = [1, 1] and int c N_I = [8/3, 10/3] for c = 2 N_1 + 4 N_2.

PROGRAM main
USE ForceVector_Method, ONLY: ForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: fc(2) = [8.0_DFP, 10.0_DFP] / 3.0_DFP
REAL(DFP) :: N(2, 2), js(2), ws(2), thickness(2), cq(2), xi(2)
INTEGER(I4B) :: ips

xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
DO ips = 1, 2
  N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
  N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
END DO
js = 1.0_DFP
ws = 1.0_DFP
thickness = 1.0_DFP
! c = 2 N_1 + 4 N_2 at the quadrature points
cq = MATMUL([2.0_DFP, 4.0_DFP], N)

! Test 1: F_I = int N_I
BLOCK
  REAL(DFP) :: ans(3)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "int N: tsize = nns")
  CALL OK(ALL(ABS(ans(1:2) - 1.0_DFP) .LT. tol), "int N: [1, 1]")
END BLOCK

! Test 2: F_I = int c N_I, c at quadrature points
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, c=cq, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. ALL(ABS(ans - fc) .LT. tol), &
          "int c N: [8/3, 10/3]")
END BLOCK

! Test 3: skipVertices, int N_I without vertex shape functions
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, skipVertices=.FALSE., tVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 2, "int N, skipVertices false: tsize = nns")

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, skipVertices=.TRUE., tVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ABS(ans(1) - 1.0_DFP) .LT. tol, &
          "int N, skipVertices: entry of node 2")

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, skipVertices=.TRUE., tVertices=2, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 0, "int N, skipVertices: nothing left, tsize = 0")
END BLOCK

! Test 4: skipVertices, int c N_I without vertex shape functions
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, c=cq, skipVertices=.FALSE., tVertices=1, &
                    ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - fc) .LT. tol), &
          "int c N, skipVertices false: full vector")

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, c=cq, skipVertices=.TRUE., tVertices=1, &
                    ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ABS(ans(1) - fc(2)) .LT. tol, &
          "int c N, skipVertices: entry of node 2")

  CALL ForceVector_(N=N, js=js, ws=ws, thickness=thickness, nns=2, &
                    nips=2, c=cq, skipVertices=.TRUE., tVertices=3, &
                    ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "int c N, skipVertices: nothing left, tsize = 0")
END BLOCK

END PROGRAM main

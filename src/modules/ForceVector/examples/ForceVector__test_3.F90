!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Space-time ForceVector_ in DOF format
!
! Space: linear line element on [0, 2], int N_I = [1, 1].
! Time: linear element on [0, 1], int T_a = [1/2, 1/2].
! Both use a 2-point Gauss rule. The entry of time node a and space
! node I is ans((a-1)*nns + I) = int T_a int c N_I.

PROGRAM main
USE ForceVector_Method, ONLY: ForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: fc(2) = [8.0_DFP, 10.0_DFP] / 3.0_DFP
REAL(DFP) :: N(2, 2), js(2), ws(2), jt(2), wt(2), one(2), xi(2)
REAL(DFP) :: c(2, 2)
INTEGER(I4B) :: ips

xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
DO ips = 1, 2
  N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
  N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
END DO
js = 1.0_DFP
ws = 1.0_DFP
jt = 0.5_DFP
wt = 1.0_DFP
one = 1.0_DFP
! c(ips, ipt) = 2 N_1 + 4 N_2 in space, constant in time
c(:, 1) = MATMUL([2.0_DFP, 4.0_DFP], N)
c(:, 2) = c(:, 1)

! Test 1: F(a, I) = int T_a int N_I
BLOCK
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "space-time int N: tsize = nns * nnt")
  CALL OK(ALL(ABS(ans(1:4) - 0.5_DFP) .LT. tol), &
          "space-time int N: all entries 1/2")
END BLOCK

! Test 2: F(a, I) = int T_a int c N_I
BLOCK
  REAL(DFP) :: ans(4)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, c=c, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "space-time int c N: tsize = nns * nnt")
  CALL OK(ALL(ABS(ans(1:2) - 0.5_DFP * fc) .LT. tol) .AND. &
          ALL(ABS(ans(3:4) - 0.5_DFP * fc) .LT. tol), &
          "space-time int c N: (a-1)*nns + I layout")
END BLOCK

! Test 3: skipVertices, int T_a int N_I
BLOCK
  REAL(DFP) :: ans(4)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, skipVertices=.TRUE., &
                    tSpaceVertices=1, tTimeVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ABS(ans(1) - 0.5_DFP) .LT. tol, &
          "int N, skipVertices: entry of time node 2, space node 2")

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, skipVertices=.TRUE., &
                    tSpaceVertices=1, tTimeVertices=2, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 0, "int N, skipVertices: nothing left, tsize = 0")

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, skipVertices=.FALSE., &
                    tSpaceVertices=1, tTimeVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 4, "int N, skipVertices false: tsize = 4")
END BLOCK

! Test 4: skipVertices, int T_a int c N_I
BLOCK
  REAL(DFP) :: ans(4)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, c=c, skipVertices=.TRUE., &
                    tSpaceVertices=1, tTimeVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ABS(ans(1) - 0.5_DFP * fc(2)) .LT. tol, &
          "int c N, skipVertices: entry of time node 2, space node 2")

  CALL ForceVector_(spaceN=N, timeN=N, js=js, ws=ws, jt=jt, wt=wt, &
                    spaceThickness=one, timeThickness=one, nns=2, nnt=2, &
                    nips=2, nipt=2, c=c, skipVertices=.FALSE., &
                    tSpaceVertices=1, tTimeVertices=1, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 4 .AND. ABS(ans(4) - 0.5_DFP * fc(2)) .LT. tol, &
          "int c N, skipVertices false: full vector")
END BLOCK

END PROGRAM main

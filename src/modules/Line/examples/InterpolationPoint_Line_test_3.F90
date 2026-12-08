!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: InterpolationPoint_Line_ with a buffer larger than order + 1.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: sentinel = 99.0_DFP

! Test 1: GLL, order 2, VEFC, buffer of 4 entries
BLOCK
  REAL(DFP) :: buf(4)
  INTEGER(I4B) :: tsize
  buf = sentinel
  CALL InterpolationPoint_Line_(order=2_I4B, ipType=GaussLegendreLobatto, &
                                ans=buf, tsize=tsize, &
                                xij=[-1.0_DFP, 1.0_DFP], layout="VEFC")
  CALL OK(tsize == 3, "GLL order 2: tsize is 3")
  CALL OK(MAXVAL(ABS(buf(1:3) - [-1.0_DFP, 1.0_DFP, 0.0_DFP])) < tol, &
          "GLL order 2: points in VEFC layout")
  CALL OK(buf(4) == sentinel, "GLL order 2: entry 4 is not touched")
END BLOCK

! Test 2: GLL, order 3, VEFC, mapped to [0, 2], buffer of 8 entries
BLOCK
  REAL(DFP) :: buf(8), a
  INTEGER(I4B) :: tsize
  a = 1.0_DFP / SQRT(5.0_DFP)
  buf = sentinel
  CALL InterpolationPoint_Line_(order=3_I4B, ipType=GaussLegendreLobatto, &
                                ans=buf, tsize=tsize, &
                                xij=[0.0_DFP, 2.0_DFP], layout="VEFC")
  CALL OK(tsize == 4, "GLL order 3: tsize is 4")
  CALL OK(MAXVAL(ABS(buf(1:4) - [0.0_DFP, 2.0_DFP, 1.0_DFP - a, &
                                 1.0_DFP + a])) < tol, &
          "GLL order 3: points on [0, 2] in VEFC layout")
  CALL OK(ALL(buf(5:8) == sentinel), "GLL order 3: entries 5:8 untouched")
END BLOCK

! Test 3: Gauss-Legendre, order 1, mapped to [0, 2], buffer of 5 entries
BLOCK
  REAL(DFP) :: buf(5), a
  INTEGER(I4B) :: tsize
  a = 1.0_DFP / SQRT(3.0_DFP)
  buf = sentinel
  CALL InterpolationPoint_Line_(order=1_I4B, ipType=GaussLegendre, &
                                ans=buf, tsize=tsize, &
                                xij=[0.0_DFP, 2.0_DFP], layout="INCREASING")
  CALL OK(tsize == 2, "GL order 1: tsize is 2")
  CALL OK(MAXVAL(ABS(buf(1:2) - [1.0_DFP - a, 1.0_DFP + a])) < tol, &
          "GL order 1: points on [0, 2]")
  CALL OK(ALL(buf(3:5) == sentinel), "GL order 1: entries 3:5 untouched")
END BLOCK

END PROGRAM main

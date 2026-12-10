!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing InterpolationPoint_Hexahedron_ with a separate order
! and point type in each direction

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: VEFC layout, written into a larger array
! Order 1 Lobatto points in y are the same as equally spaced points
BLOCK
  REAL(DFP) :: ans(4, 30)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol

  ans = 99.0_DFP
  x = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=3_I4B)
  CALL InterpolationPoint_Hexahedron_(p=2_I4B, q=1_I4B, r=3_I4B, &
                                      ipType1=ipopt%Equidistance, &
                                      ipType2=ipopt%GaussLegendreLobatto, &
                                      ipType3=ipopt%Equidistance, &
                                      ans=ans, nrow=nrow, ncol=ncol, &
                                      layout="VEFC")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 24, "VEFC: nrow=3, ncol=24")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:24) - x)) .LT. tol, &
          "VEFC: equally spaced points")
  CALL OK(ALL(ans(4, :) .EQ. 99.0_DFP) .AND. &
          ALL(ans(:, 25:) .EQ. 99.0_DFP), "VEFC: the rest is unchanged")
END BLOCK

! Test 2: INCREASING layout, x is slowest and z is fastest
BLOCK
  REAL(DFP) :: ans(3, 12), expected(3, 12)
  INTEGER(I4B) :: nrow, ncol, ii, jj, kk, cnt

  cnt = 0
  DO ii = -1, 1
    DO jj = -1, 1, 2
      DO kk = -1, 1, 2
        cnt = cnt + 1
        expected(:, cnt) = REAL([ii, jj, kk], DFP)
      END DO
    END DO
  END DO

  CALL InterpolationPoint_Hexahedron_(p=2_I4B, q=1_I4B, r=1_I4B, &
                                      ipType1=ipopt%Equidistance, &
                                      ipType2=ipopt%Equidistance, &
                                      ipType3=ipopt%Equidistance, &
                                      ans=ans, nrow=nrow, ncol=ncol, &
                                      layout="INCREASING")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 12, "INCREASING: nrow=3, ncol=12")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "INCREASING: all points")
END BLOCK

! Test 3: xij maps the points to the box [0,2] x [0,1] x [0,3]
BLOCK
  REAL(DFP) :: ans(3, 30), xij(3, 8)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol

  xij = RESHAPE([0, 0, 0, 2, 0, 0, 2, 1, 0, 0, 1, 0, &
                 0, 0, 3, 2, 0, 3, 2, 1, 3, 0, 1, 3], [3, 8])
  x = EquidistancePoint_Hexahedron(order=2_I4B, xij=xij)
  CALL InterpolationPoint_Hexahedron_(order=2_I4B, &
                                      ipType=ipopt%Equidistance, &
                                      ans=ans, nrow=nrow, ncol=ncol, &
                                      layout="VEFC", xij=xij)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 27, "box: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:27) - x)) .LT. tol, "box: all points")
END BLOCK

END PROGRAM main

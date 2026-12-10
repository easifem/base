!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing IJ2VEFC_Quadrangle_AntiClockwise for grids with a single
! row or column of points, and for grids whose interior is such a grid

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: p=0, q=3, the points are the single column of the grid
BLOCK
  REAL(DFP) :: xi(1, 4), eta(1, 4), temp(2, 4)

  CALL MakeGrid(xi=xi, eta=eta)
  temp = -100.0_DFP
  CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=xi, eta=eta, temp=temp, &
                                        p=0_I4B, q=3_I4B, startNode=1_I4B)
  CALL OK(MAXVAL(ABS(temp(1, :) - xi(1, :))) .LT. tol .AND. &
          MAXVAL(ABS(temp(2, :) - eta(1, :))) .LT. tol, &
          "p=0, q=3: all points in increasing y")
END BLOCK

! Test 2: p=3, q=0, the points are the single row of the grid
BLOCK
  REAL(DFP) :: xi(4, 1), eta(4, 1), temp(2, 4)

  CALL MakeGrid(xi=xi, eta=eta)
  temp = -100.0_DFP
  CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=xi, eta=eta, temp=temp, &
                                        p=3_I4B, q=0_I4B, startNode=1_I4B)
  CALL OK(MAXVAL(ABS(temp(1, :) - xi(:, 1))) .LT. tol .AND. &
          MAXVAL(ABS(temp(2, :) - eta(:, 1))) .LT. tol, &
          "p=3, q=0: all points in increasing x")
END BLOCK

! Test 3: p=2, q=4, the last three points are the interior column
BLOCK
  REAL(DFP) :: xi(3, 5), eta(3, 5), temp(2, 15)

  CALL MakeGrid(xi=xi, eta=eta)
  temp = -100.0_DFP
  CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=xi, eta=eta, temp=temp, &
                                        p=2_I4B, q=4_I4B, startNode=1_I4B)
  CALL OK(MAXVAL(ABS(temp(1, 13:15) - xi(2, 2:4))) .LT. tol .AND. &
          MAXVAL(ABS(temp(2, 13:15) - eta(2, 2:4))) .LT. tol, &
          "p=2, q=4: interior points come last, in increasing y")
END BLOCK

! Test 4: p=4, q=2, the last three points are the interior row
BLOCK
  REAL(DFP) :: xi(5, 3), eta(5, 3), temp(2, 15)

  CALL MakeGrid(xi=xi, eta=eta)
  temp = -100.0_DFP
  CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=xi, eta=eta, temp=temp, &
                                        p=4_I4B, q=2_I4B, startNode=1_I4B)
  CALL OK(MAXVAL(ABS(temp(1, 13:15) - xi(2:4, 2))) .LT. tol .AND. &
          MAXVAL(ABS(temp(2, 13:15) - eta(2:4, 2))) .LT. tol, &
          "p=4, q=2: interior points come last, in increasing x")
END BLOCK

CONTAINS

! Grid point (ii, jj) has the coordinates (ii, 10 * jj)
SUBROUTINE MakeGrid(xi, eta)
  REAL(DFP), INTENT(OUT) :: xi(:, :), eta(:, :)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, SIZE(xi, 2)
    DO ii = 1, SIZE(xi, 1)
      xi(ii, jj) = REAL(ii, DFP)
      eta(ii, jj) = 10.0_DFP * REAL(jj, DFP)
    END DO
  END DO
END SUBROUTINE MakeGrid

END PROGRAM main

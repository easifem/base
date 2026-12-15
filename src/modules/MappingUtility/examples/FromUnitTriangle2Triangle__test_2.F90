!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromUnitTriangle2Triangle_ when xin is a part of ans
!
! The Fortran standard does not allow this call. New code must pass a
! copy of the points. The test makes sure that the routine reads a point
! before it writes it.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromUnitTriangle2Triangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the centroid of a triangle in 2D
BLOCK
  REAL(DFP) :: ans(2, 1), x1(2), x2(2), x3(2)
  INTEGER(I4B) :: nrow, ncol

  x1 = [0.0_DFP, 0.0_DFP]
  x2 = [2.0_DFP, 1.0_DFP]
  x3 = [0.0_DFP, 1.0_DFP]

  ans = 1.0_DFP / 3.0_DFP
  CALL FromUnitTriangle2Triangle_(xin=ans(1:2, :), x1=x1, x2=x2, x3=x3, &
                                  ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "2D: nrow and ncol")
  CALL OK(ALL(ABS(ans - 2.0_DFP / 3.0_DFP) .LT. tol), &
          "2D: centroid, mapped in place")
END BLOCK

! Test 2: several points of a triangle in 3D
BLOCK
  REAL(DFP) :: ans(3, 3), x1(3), x2(3), x3(3)
  INTEGER(I4B) :: nrow, ncol

  x1 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x2 = [5.0_DFP, 4.0_DFP, 2.0_DFP]
  x3 = [4.0_DFP, 7.0_DFP, 9.0_DFP]

  ans(:, 1) = [0.0_DFP, 0.0_DFP, -100.0_DFP]
  ans(:, 2) = [1.0_DFP, 0.0_DFP, -100.0_DFP]
  ans(:, 3) = [0.0_DFP, 1.0_DFP, -100.0_DFP]
  CALL FromUnitTriangle2Triangle_(xin=ans(1:2, :), x1=x1, x2=x2, x3=x3, &
                                  ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "3D: nrow and ncol")
  CALL OK(ALL(ABS(ans(:, 1) - x1) .LT. tol), "3D: vertex 1 goes to x1")
  CALL OK(ALL(ABS(ans(:, 2) - x2) .LT. tol), "3D: vertex 2 goes to x2")
  CALL OK(ALL(ABS(ans(:, 3) - x3) .LT. tol), "3D: vertex 3 goes to x3")
END BLOCK
END PROGRAM main

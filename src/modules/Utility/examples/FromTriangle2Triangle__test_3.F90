!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromTriangle2Triangle_ when xin is a part of ans
!
! The Fortran standard does not allow this call. New code must pass a
! copy of the points. The test makes sure that the routine reads a point
! before it writes it.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromTriangle2Triangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! points of the unit triangle
REAL(DFP), PARAMETER :: xu(2, 4) = RESHAPE( &
                        [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
                         0.0_DFP, 1.0_DFP, 0.25_DFP, 0.5_DFP], [2, 4])
! vertices of a triangle in 3D, every coordinate depends on xi and eta
REAL(DFP), PARAMETER :: x1(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: x2(3) = [5.0_DFP, 4.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: x3(3) = [4.0_DFP, 7.0_DFP, 9.0_DFP]

REAL(DFP) :: want(3, 4)
INTEGER(I4B) :: jj

DO jj = 1, 4
  want(:, jj) = x1 + (x2 - x1) * xu(1, jj) + (x3 - x1) * xu(2, jj)
END DO

! Test 1: unit triangle to a triangle in 3D
BLOCK
  REAL(DFP) :: ans(3, 4)
  INTEGER(I4B) :: nrow, ncol

  ans(1:2, :) = xu
  ans(3, :) = -100.0_DFP
  CALL FromTriangle2Triangle_(xin=ans(1:2, :), ans=ans, nrow=nrow, &
                              ncol=ncol, from="UNIT", to="TRIANGLE", &
                              x1=x1, x2=x2, x3=x3)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "UT: nrow and ncol")
  CALL OK(ALL(ABS(ans - want) .LT. tol), "UT: mapped in place")
END BLOCK

! Test 2: biunit triangle to a triangle in 3D
BLOCK
  REAL(DFP) :: ans(3, 4)
  INTEGER(I4B) :: nrow, ncol

  ans(1:2, :) = 2.0_DFP * xu - 1.0_DFP
  ans(3, :) = -100.0_DFP
  CALL FromTriangle2Triangle_(xin=ans(1:2, :), ans=ans, nrow=nrow, &
                              ncol=ncol, from="BIUNIT", to="TRIANGLE", &
                              x1=x1, x2=x2, x3=x3)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "BT: nrow and ncol")
  CALL OK(ALL(ABS(ans - want) .LT. tol), "BT: mapped in place")
END BLOCK
END PROGRAM main

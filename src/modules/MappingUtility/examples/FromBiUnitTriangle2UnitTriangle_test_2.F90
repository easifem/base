!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Maps between triangles when xin has a row of weights
!
! The routines must read and write only the two coordinate rows.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitTriangle2UnitTriangle
USE MappingUtility, ONLY: FromTriangle2Triangle_
USE MappingUtility, ONLY: FromUnitTriangle2BiUnitTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: guard = -100.0_DFP
! the third row holds weights
REAL(DFP), PARAMETER :: xb(3, 2) = RESHAPE( &
                        [0.0_DFP, -1.0_DFP, 5.0_DFP, &
                         -0.5_DFP, 0.5_DFP, 6.0_DFP], [3, 2])
REAL(DFP), PARAMETER :: xu(3, 2) = RESHAPE( &
                        [0.5_DFP, 0.0_DFP, 5.0_DFP, &
                         0.25_DFP, 0.75_DFP, 6.0_DFP], [3, 2])

! Test 1: biunit to unit
BLOCK
  REAL(DFP) :: ans(4, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  CALL FromTriangle2Triangle_(xin=xb, ans=ans, nrow=nrow, ncol=ncol, &
                              from="BIUNIT", to="UNIT")
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "BU: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, :) - xu(1:2, :)) .LT. tol), "BU: points")
  CALL OK(ALL(ans(3:4, :) .EQ. guard), "BU: other rows unchanged")
END BLOCK

! Test 2: unit to biunit
BLOCK
  REAL(DFP) :: ans(4, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  CALL FromTriangle2Triangle_(xin=xu, ans=ans, nrow=nrow, ncol=ncol, &
                              from="UNIT", to="BIUNIT")
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "UB: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, :) - xb(1:2, :)) .LT. tol), "UB: points")
  CALL OK(ALL(ans(3:4, :) .EQ. guard), "UB: other rows unchanged")
END BLOCK

! Test 3: copy
BLOCK
  REAL(DFP) :: ans(4, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  CALL FromTriangle2Triangle_(xin=xu, ans=ans, nrow=nrow, ncol=ncol, &
                              from="UNIT", to="UNIT")
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "UU: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, :) - xu(1:2, :)) .LT. tol), "UU: points")
  CALL OK(ALL(ans(3:4, :) .EQ. guard), "UU: other rows unchanged")
END BLOCK

! Test 4: functions
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = FromBiUnitTriangle2UnitTriangle(xb)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "biunit to unit: shape")
  CALL OK(ALL(ABS(ans(1:2, :) - xu(1:2, :)) .LT. tol), &
          "biunit to unit: points")

  ans = FromUnitTriangle2BiUnitTriangle(xu)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "unit to biunit: shape")
  CALL OK(ALL(ABS(ans(1:2, :) - xb(1:2, :)) .LT. tol), &
          "unit to biunit: points")
END BLOCK
END PROGRAM main

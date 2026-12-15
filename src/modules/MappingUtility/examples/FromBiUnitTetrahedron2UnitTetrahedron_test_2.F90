!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Maps between tetrahedrons when xin has a row of weights
!
! The routines must read and write only the three coordinate rows.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitTetrahedron2UnitTetrahedron
USE MappingUtility, ONLY: FromBiUnitTetrahedron2UnitTetrahedron_
USE MappingUtility, ONLY: FromUnitTetrahedron2BiUnitTetrahedron
USE MappingUtility, ONLY: FromUnitTetrahedron2BiUnitTetrahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: guard = -100.0_DFP
! the fourth row holds weights
REAL(DFP), PARAMETER :: xb(4, 2) = RESHAPE( &
                        [0.0_DFP, -1.0_DFP, -1.0_DFP, 5.0_DFP, &
                         -0.5_DFP, 0.0_DFP, -1.0_DFP, 6.0_DFP], [4, 2])
REAL(DFP), PARAMETER :: xu(4, 2) = RESHAPE( &
                        [0.5_DFP, 0.0_DFP, 0.0_DFP, 5.0_DFP, &
                         0.25_DFP, 0.5_DFP, 0.0_DFP, 6.0_DFP], [4, 2])

! Test 1: biunit to unit
BLOCK
  REAL(DFP) :: ans(4, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  CALL FromBiUnitTetrahedron2UnitTetrahedron_(xb, ans, nrow, ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 2, "BU: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:3, :) - xu(1:3, :)) .LT. tol), "BU: points")
  CALL OK(ALL(ans(4, :) .EQ. guard), "BU: row 4 unchanged")
END BLOCK

! Test 2: unit to biunit
BLOCK
  REAL(DFP) :: ans(4, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  CALL FromUnitTetrahedron2BiUnitTetrahedron_(xu, ans, nrow, ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 2, "UB: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:3, :) - xb(1:3, :)) .LT. tol), "UB: points")
  CALL OK(ALL(ans(4, :) .EQ. guard), "UB: row 4 unchanged")
END BLOCK

! Test 3: functions
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = FromBiUnitTetrahedron2UnitTetrahedron(xb)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "biunit to unit: shape")
  CALL OK(ALL(ABS(ans(1:3, :) - xu(1:3, :)) .LT. tol), &
          "biunit to unit: points")

  ans = FromUnitTetrahedron2BiUnitTetrahedron(xu)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "unit to biunit: shape")
  CALL OK(ALL(ABS(ans(1:3, :) - xb(1:3, :)) .LT. tol), &
          "unit to biunit: points")
END BLOCK
END PROGRAM main

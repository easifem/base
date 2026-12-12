!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Maps between quadrangles when xin has a row of weights
!
! The functions must return only the two coordinate rows.

PROGRAM main
USE GlobalData, ONLY: DFP
USE MappingUtility, ONLY: FromBiUnitQuadrangle2UnitQuadrangle
USE MappingUtility, ONLY: FromUnitQuadrangle2BiUnitQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! the third row holds weights
REAL(DFP), PARAMETER :: xb(3, 2) = RESHAPE( &
                        [0.0_DFP, -1.0_DFP, 5.0_DFP, &
                         -0.5_DFP, 0.5_DFP, 6.0_DFP], [3, 2])
REAL(DFP), PARAMETER :: xu(3, 2) = RESHAPE( &
                        [0.5_DFP, 0.0_DFP, 5.0_DFP, &
                         0.25_DFP, 0.75_DFP, 6.0_DFP], [3, 2])

! Test 1: biunit to unit
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = FromBiUnitQuadrangle2UnitQuadrangle(xb)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "biunit to unit: shape")
  CALL OK(ALL(ABS(ans(1:2, :) - xu(1:2, :)) .LT. tol), &
          "biunit to unit: points")
END BLOCK

! Test 2: unit to biunit
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = FromUnitQuadrangle2BiUnitQuadrangle(xu)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "unit to biunit: shape")
  CALL OK(ALL(ABS(ans(1:2, :) - xb(1:2, :)) .LT. tol), &
          "unit to biunit: points")
END BLOCK
END PROGRAM main

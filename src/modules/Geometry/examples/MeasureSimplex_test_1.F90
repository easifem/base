!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Length, area or volume of an element with MeasureSimplex
!
! Description:
!   MeasureSimplex returns the measure of an element with vertex
!   coordinates xij (one vertex per column): the length of a line, the
!   area of a 2D element, the volume of a 3D element. The reference
!   element selects the formula.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: MeasureSimplex
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: length of a line from 1 to 4
BLOCK
  TYPE(ReferenceLine_) :: obj
  REAL(DFP) :: xij(1, 2)
  obj = ReferenceLine(nsd=1)
  xij(1, :) = [1.0_DFP, 4.0_DFP]
  CALL OK(ABS(MeasureSimplex(obj, xij) - 3.0_DFP) .LT. tol, "line length")
END BLOCK

! Test 2: area of the unit triangle
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(ABS(MeasureSimplex(obj, obj%xij) - 0.5_DFP) .LT. tol, &
          "unit triangle area")
END BLOCK

! Test 3: area of a 2 by 3 rectangle
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  REAL(DFP) :: xij(2, 4)
  obj = ReferenceQuadrangle(nsd=2)
  xij = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
                 2.0_DFP, 3.0_DFP, 0.0_DFP, 3.0_DFP], [2, 4])
  CALL OK(ABS(MeasureSimplex(obj, xij) - 6.0_DFP) .LT. tol, &
          "rectangle area")
END BLOCK

END PROGRAM main

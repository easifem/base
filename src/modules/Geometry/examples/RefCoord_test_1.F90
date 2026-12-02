!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Vertex coordinates of reference elements with RefCoord
!
! Description:
!   RefCoord returns the vertex coordinates of the reference element of
!   an element type, one vertex per column. RefCoord_ writes the same
!   values into a caller array and returns the used shape.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: RefCoord
USE ReferenceElement_Method, ONLY: RefCoord_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: unit triangle; the element order does not matter
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: expected(2, 3)
  expected = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
                      0.0_DFP, 1.0_DFP], [2, 3])
  xij = RefCoord(Triangle6, "UNIT")
  CALL OK(ALL(SHAPE(xij) .EQ. [2, 3]), "RefCoord: triangle shape")
  CALL OK(MAXVAL(ABS(xij - expected)) .LT. tol, &
          "RefCoord: unit triangle vertices")
END BLOCK

! Test 2: biunit quadrangle
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: expected(2, 4)
  expected = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                      1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  xij = RefCoord(Quadrangle4, "BIUNIT")
  CALL OK(ALL(SHAPE(xij) .EQ. [2, 4]), "RefCoord: quadrangle shape")
  CALL OK(MAXVAL(ABS(xij - expected)) .LT. tol, &
          "RefCoord: biunit quadrangle vertices")
END BLOCK

! Test 3: point gives one column of 3 zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  xij = RefCoord(Point1, "UNIT")
  CALL OK(ALL(SHAPE(xij) .EQ. [3, 1]) .AND. ALL(xij .EQ. 0.0_DFP), &
          "RefCoord: point")
END BLOCK

! Test 4: RefCoord_ gives the same values as RefCoord
BLOCK
  REAL(DFP) :: ans(3, 8)
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B) :: nrow, ncol
  CALL RefCoord_(Hexahedron8, "BIUNIT", ans, nrow, ncol)
  xij = RefCoord(Hexahedron8, "BIUNIT")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 8, "RefCoord_: hexahedron shape")
  CALL OK(MAXVAL(ABS(ans(1:nrow, 1:ncol) - xij)) .LT. tol, &
          "RefCoord_: hexahedron equals RefCoord")

  CALL RefCoord_(Line3, "UNIT", ans, nrow, ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 2, "RefCoord_: line shape")
  CALL OK(ABS(ans(1, 1)) .LT. tol .AND. ABS(ans(1, 2) - 1.0_DFP) .LT. tol, &
          "RefCoord_: unit line is [0, 1]")
END BLOCK

! Test 5: RefCoord_ with an unknown element type gives an empty shape
BLOCK
  REAL(DFP) :: ans(3, 8)
  INTEGER(I4B) :: nrow, ncol
  CALL RefCoord_(-1_I4B, "UNIT", ans, nrow, ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "RefCoord_: unknown element")
END BLOCK

END PROGRAM main

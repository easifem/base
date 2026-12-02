!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ReferencePoint(nsd, xij), function returning a ReferencePoint_

PROGRAM main
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Point
USE ReferencePoint_Method, ONLY: ReferencePoint
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: without xij the coordinates are zero
BLOCK
  TYPE(ReferencePoint_) :: obj

  obj = ReferencePoint(nsd=3)
  CALL OK(ALL(SHAPE(obj%xiJ) .EQ. [3, 1]), "default: shape of xiJ")
  CALL OK(ALL(ABS(obj%xiJ) .LT. tol), "default: xiJ is 0")
  CALL OK(obj%nsd .EQ. 3, "default: nsd")
  CALL OK(obj%name .EQ. Point, "default: name")
  CALL OK(obj%order .EQ. 0, "default: order")
  CALL OK(ALL(obj%topology(1)%nptrs .EQ. [1]), "default: topology")
END BLOCK

! Test 2: with xij
BLOCK
  TYPE(ReferencePoint_) :: obj
  REAL(DFP) :: xij(3, 1)

  xij(:, 1) = [0.5_DFP, 1.5_DFP, -2.5_DFP]
  obj = ReferencePoint(nsd=2, xij=xij)
  CALL OK(ALL(ABS(obj%xiJ - xij) .LT. tol), "xij: coordinates")
  CALL OK(obj%nsd .EQ. 2, "xij: nsd")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate a ReferencePoint_ with and without coordinates

PROGRAM main
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Point
USE ReferencePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: without xij the coordinates are zero
BLOCK
  TYPE(ReferencePoint_) :: obj

  CALL Initiate(obj=obj, nsd=3)
  CALL OK(ALL(SHAPE(obj%xiJ) .EQ. [3, 1]), "default: shape of xiJ")
  CALL OK(ALL(ABS(obj%xiJ) .LT. tol), "default: xiJ is 0")
  CALL OK(ALL(obj%entityCounts .EQ. [1, 0, 0, 0]), "default: entityCounts")
  CALL OK(obj%xiDimension .EQ. 0, "default: xiDimension")
  CALL OK(obj%order .EQ. 0, "default: order")
  CALL OK(obj%nsd .EQ. 3, "default: nsd")
  CALL OK(obj%name .EQ. Point, "default: name")
END BLOCK

! Test 2: the topology holds one point with node 1
BLOCK
  TYPE(ReferencePoint_) :: obj

  CALL Initiate(obj=obj, nsd=2)
  CALL OK(SIZE(obj%topology) .EQ. 1, "topology: size")
  CALL OK(ALL(obj%topology(1)%nptrs .EQ. [1]), "topology: nptrs")
  CALL OK(obj%topology(1)%name .EQ. Point, "topology: name")
  CALL OK(obj%topology(1)%xiDimension .EQ. 0, "topology: xiDimension")
  CALL OK(ASSOCIATED(obj%highOrderElement), "highOrderElement is set")
END BLOCK

! Test 3: with xij, a second call resets the coordinates
BLOCK
  TYPE(ReferencePoint_) :: obj
  REAL(DFP) :: xij(3, 1)

  xij(:, 1) = [1.0_DFP, -2.0_DFP, 3.0_DFP]
  CALL Initiate(obj=obj, nsd=1, xij=xij)
  CALL OK(ALL(ABS(obj%xiJ - xij) .LT. tol), "xij: coordinates")
  CALL OK(obj%nsd .EQ. 1, "xij: nsd")

  CALL Initiate(obj=obj, nsd=2)
  CALL OK(ALL(ABS(obj%xiJ) .LT. tol), "second call: xiJ is 0 again")
  CALL OK(obj%nsd .EQ. 2, "second call: nsd")
  CALL OK(SIZE(obj%topology) .EQ. 1, "second call: one topology")
END BLOCK

END PROGRAM main

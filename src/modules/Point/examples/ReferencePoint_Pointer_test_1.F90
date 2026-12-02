!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ReferencePoint_Pointer(nsd, xij), pointer to a new ReferencePoint_

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Point
USE ReferencePoint_Method, ONLY: ReferencePoint_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: without xij, stored in a pointer to the parent type
BLOCK
  CLASS(ReferenceElement_), POINTER :: obj

  obj => ReferencePoint_Pointer(nsd=3)
  CALL OK(ASSOCIATED(obj), "default: associated")
  SELECT TYPE (obj)
  TYPE IS (ReferencePoint_)
    CALL OK(.TRUE., "default: dynamic type is ReferencePoint_")
  CLASS DEFAULT
    CALL OK(.FALSE., "default: dynamic type is ReferencePoint_")
  END SELECT
  CALL OK(ALL(ABS(obj%xiJ) .LT. tol), "default: xiJ is 0")
  CALL OK(obj%name .EQ. Point, "default: name")
  CALL OK(obj%nsd .EQ. 3, "default: nsd")
  DEALLOCATE (obj)
END BLOCK

! Test 2: with xij, two calls give two objects
BLOCK
  CLASS(ReferencePoint_), POINTER :: obj, obj2
  REAL(DFP) :: xij(3, 1)

  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj => ReferencePoint_Pointer(nsd=2, xij=xij)
  obj2 => ReferencePoint_Pointer(nsd=2)
  CALL OK(ALL(ABS(obj%xiJ - xij) .LT. tol), "xij: coordinates")
  CALL OK(ALL(ABS(obj2%xiJ) .LT. tol), "xij: other object not changed")
  DEALLOCATE (obj)
  DEALLOCATE (obj2)
END BLOCK

END PROGRAM main

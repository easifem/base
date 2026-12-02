!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: HighOrderElement_Point copies the point, the order has no effect

PROGRAM main
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Point
USE ReferencePoint_Method, ONLY: HighOrderElement_Point
USE ReferencePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(ReferencePoint_) :: refelem
REAL(DFP) :: xij(3, 1)

xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL Initiate(obj=refelem, nsd=3, xij=xij)

! Test 1: direct call
BLOCK
  TYPE(ReferencePoint_) :: obj

  CALL HighOrderElement_Point(refelem=refelem, order=2, obj=obj, &
                              ipType=Equidistance)
  CALL OK(obj%name .EQ. Point, "direct: name")
  CALL OK(obj%nsd .EQ. 3, "direct: nsd")
  CALL OK(obj%order .EQ. 0, "direct: order stays 0")
  CALL OK(ALL(ABS(obj%xiJ - xij) .LT. tol), "direct: coordinates")
  CALL OK(ALL(obj%topology(1)%nptrs .EQ. [1]), "direct: topology")
END BLOCK

! Test 2: call through the procedure pointer of the element
BLOCK
  TYPE(ReferencePoint_) :: obj

  CALL refelem%highOrderElement(order=3, highOrderobj=obj, &
                                ipType=Equidistance)
  CALL OK(obj%order .EQ. 0, "pointer: order stays 0")
  CALL OK(ALL(ABS(obj%xiJ - xij) .LT. tol), "pointer: coordinates")
  CALL OK(ASSOCIATED(obj%highOrderElement), "pointer: is copied")
END BLOCK

END PROGRAM main

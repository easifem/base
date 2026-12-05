!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing highorder_refelem as a public abstract interface
!
! A user declares a procedure pointer with
! `PROCEDURE(highorder_refelem)` and calls it.

PROGRAM main
USE BaseType, ONLY: highorder_refelem
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a user procedure pointer with the interface
BLOCK
  PROCEDURE(highorder_refelem), POINTER :: func => NULL()
  TYPE(ReferenceElement_) :: obj, highOrderObj
  CALL OK(.NOT. ASSOCIATED(func), "null at start")
  obj%name = Line2
  func => SetOrder
  CALL func(obj=obj, order=4_I4B, highOrderobj=highOrderObj, &
            ipType=GaussLobatto)
  CALL OK(highOrderObj%name .EQ. Line2, "name is copied")
  CALL OK(highOrderObj%order .EQ. 4, "order is set")
  CALL OK(highOrderObj%interpolationPointType .EQ. GaussLobatto, &
          "ipType is set")
END BLOCK

CONTAINS

!> Copies the name of obj and sets the order of highOrderobj
SUBROUTINE SetOrder(obj, order, highOrderobj, ipType)
  CLASS(ReferenceElement_), INTENT(IN) :: obj
  !! linear element
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the new element
  CLASS(ReferenceElement_), INTENT(INOUT) :: highOrderobj
  !! new element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of interpolation points
  highOrderobj%name = obj%name
  highOrderobj%order = order
  highOrderobj%interpolationPointType = ipType
END SUBROUTINE SetOrder

END PROGRAM main

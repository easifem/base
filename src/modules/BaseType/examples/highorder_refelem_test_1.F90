!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing highorder_refelem
!
! highorder_refelem is the interface of the procedure pointer
! highOrderElement of ReferenceElement_. The test sets this pointer.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the pointer is null by default
BLOCK
  TYPE(ReferenceElement_) :: obj
  CALL OK(.NOT. ASSOCIATED(obj%highOrderElement), "null by default")
END BLOCK

! Test 2: the object is passed as obj
BLOCK
  TYPE(ReferenceElement_) :: obj, highOrderObj
  obj%name = Line2
  obj%highOrderElement => SetOrder
  CALL obj%highOrderElement(order=3_I4B, highOrderobj=highOrderObj, &
                            ipType=GaussLobatto)
  CALL OK(highOrderObj%name .EQ. Line2, "obj is passed")
  CALL OK(highOrderObj%order .EQ. 3, "order is passed")
  CALL OK(highOrderObj%interpolationPointType .EQ. GaussLobatto, &
          "ipType is passed")
  CALL OK(obj%order .EQ. 0, "obj does not change")
  CALL OK(obj%interpolationPointType .EQ. Equidistance, &
          "default point type of obj does not change")
END BLOCK

! Test 3: the pointer works for an extended type
BLOCK
  TYPE(ReferenceLine_) :: obj, highOrderObj
  obj%name = Line2
  obj%highOrderElement => SetOrder
  CALL obj%highOrderElement(order=2_I4B, highOrderobj=highOrderObj, &
                            ipType=Equidistance)
  CALL OK(highOrderObj%order .EQ. 2, "ReferenceLine_")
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TotalEntities_Pyramid, TotalNodesInElement_Pyramid,
! ElementOrder_Pyramid and MaxOrder_Pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE ReferencePyramid_Method, ONLY: ElementOrder_Pyramid
USE ReferencePyramid_Method, ONLY: MaxOrder_Pyramid
USE ReferencePyramid_Method, ONLY: TotalEntities_Pyramid
USE ReferencePyramid_Method, ONLY: TotalNodesInElement_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: total nodes in each pyramid element
BLOCK
  CALL OK(TotalNodesInElement_Pyramid(Pyramid5) == 5, &
          "TotalNodesInElement_Pyramid: Pyramid5")
  CALL OK(TotalNodesInElement_Pyramid(Pyramid13) == 13, &
          "TotalNodesInElement_Pyramid: Pyramid13")
  CALL OK(TotalNodesInElement_Pyramid(Pyramid14) == 14, &
          "TotalNodesInElement_Pyramid: Pyramid14")
  CALL OK(TotalNodesInElement_Pyramid(-1_I4B) == 0, &
          "TotalNodesInElement_Pyramid: unknown type")
END BLOCK

! Test 2: order of each pyramid element
BLOCK
  CALL OK(ElementOrder_Pyramid(Pyramid5) == 1, &
          "ElementOrder_Pyramid: Pyramid5")
  CALL OK(ElementOrder_Pyramid(Pyramid13) == 2, &
          "ElementOrder_Pyramid: Pyramid13")
  CALL OK(ElementOrder_Pyramid(Pyramid14) == 2, &
          "ElementOrder_Pyramid: Pyramid14")
  CALL OK(ElementOrder_Pyramid(-1_I4B) == 0, &
          "ElementOrder_Pyramid: unknown type")
END BLOCK

! Test 3: a pyramid has 5 points, 8 edges, 5 faces and 1 cell
BLOCK
  INTEGER(I4B) :: counts(4)
  counts = TotalEntities_Pyramid(Pyramid5)
  CALL OK(ALL(counts == [5, 8, 5, 1]), &
          "TotalEntities_Pyramid: Pyramid5")
  counts = TotalEntities_Pyramid(Pyramid14)
  CALL OK(ALL(counts == [14, 8, 5, 1]), &
          "TotalEntities_Pyramid: Pyramid14")
END BLOCK

! Test 4: maximum order is at least 1
BLOCK
  CALL OK(MaxOrder_Pyramid >= 1, "MaxOrder_Pyramid >= 1")
END BLOCK
END PROGRAM main

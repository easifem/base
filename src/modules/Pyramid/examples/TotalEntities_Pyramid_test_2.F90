!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the edge count of TotalEntities_Pyramid (issue #899)

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid5
USE ReferenceElement_Method, ONLY: TotalEntities
USE ReferencePyramid_Method, ONLY: GetEdgeConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: TotalEntities_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the edge count does not depend on the element type
BLOCK
  CALL OK(ALL(TotalEntities_Pyramid(Pyramid13) .EQ. [13, 8, 5, 1]), &
          "TotalEntities_Pyramid: Pyramid13")
  CALL OK(ALL(TotalEntities_Pyramid(-1_I4B) .EQ. [0, 8, 5, 1]), &
          "TotalEntities_Pyramid: unknown type")
END BLOCK

! Test 2: same counts as the reference element
BLOCK
  TYPE(ReferencePyramid_) :: obj
  CALL Initiate(obj=obj, nsd=3_I4B)
  CALL OK(ALL(TotalEntities_Pyramid(Pyramid5) .EQ. obj%entityCounts), &
          "TotalEntities_Pyramid: same as Initiate")
END BLOCK

! Test 3: same number of edges as the edge connectivity
BLOCK
  INTEGER(I4B) :: con(2, 8), counts(4), ncol
  counts = TotalEntities_Pyramid(Pyramid5)
  CALL GetEdgeConnectivity_Pyramid(con=con, ncol=ncol)
  CALL OK(counts(2) .EQ. ncol, &
          "TotalEntities_Pyramid: same as GetEdgeConnectivity_Pyramid")
END BLOCK

! Test 4: the generic routine gives the same counts
BLOCK
  CALL OK(ALL(TotalEntities(Pyramid5) .EQ. [5, 8, 5, 1]), &
          "TotalEntities: Pyramid5")
END BLOCK
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing FacetElements_Prism with both overloads

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferencePrism_Method, ONLY: FacetElements_Prism
USE ReferencePrism_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferencePrism_) :: ref
TYPE(ReferenceElement_) :: facets(5)

! Test 1: facets of a reference prism
CALL Initiate(obj=ref, nsd=3_I4B)
CALL FacetElements_Prism(refelem=ref, ans=facets)
CALL CheckFacets([Triangle3, Quadrangle4, Quadrangle4, Quadrangle4, &
                  Triangle3], 1_I4B, [3, 4, 4, 4, 3], "refelem")
CALL CheckSurface(1_I4B, [1, 3, 2], "refelem: facet 1 nodes")
CALL CheckSurface(4_I4B, [1, 4, 6, 3], "refelem: facet 4 nodes")

! Test 2: facets of Prism6
CALL FacetElements_Prism(elemType=Prism6, nsd=3_I4B, ans=facets)
CALL CheckFacets([Triangle3, Quadrangle4, Quadrangle4, Quadrangle4, &
                  Triangle3], 1_I4B, [3, 4, 4, 4, 3], "Prism6")
CALL CheckSurface(1_I4B, [1, 3, 2], "Prism6: facet 1 nodes")
CALL CheckSurface(4_I4B, [1, 4, 6, 3], "Prism6: facet 4 nodes")

! Test 3: facets of Prism15, which reuses the filled array
CALL FacetElements_Prism(elemType=Prism15, nsd=3_I4B, ans=facets)
CALL CheckFacets([Triangle6, Quadrangle8, Quadrangle8, Quadrangle8, &
                  Triangle6], 2_I4B, [6, 8, 8, 8, 6], "Prism15")
CALL CheckSurface(5_I4B, [4, 5, 6, 13, 15, 14], "Prism15: facet 5 nodes")

! Test 4: facets of Prism18
CALL FacetElements_Prism(elemType=Prism18, nsd=3_I4B, ans=facets)
CALL CheckFacets([Triangle6, Quadrangle9, Quadrangle9, Quadrangle9, &
                  Triangle6], 2_I4B, [6, 9, 9, 9, 6], "Prism18")
CALL CheckSurface(3_I4B, [1, 2, 5, 4, 7, 11, 13, 9, 16], &
                  "Prism18: facet 3 nodes")

CONTAINS

! Checks the metadata and the array sizes of all facets
SUBROUTINE CheckFacets(names, order, tnodes, label)
  INTEGER(I4B), INTENT(IN) :: names(5)
  !! Expected element types
  INTEGER(I4B), INTENT(IN) :: order
  !! Expected order of all facets
  INTEGER(I4B), INTENT(IN) :: tnodes(5)
  !! Expected number of nodes
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the checks
  INTEGER(I4B) :: ii, tedges
  LOGICAL :: isok

  CALL OK(ALL(facets%name .EQ. names), label//": names")
  CALL OK(ALL(facets%order .EQ. order), label//": order")
  CALL OK(ALL(facets%nsd .EQ. 3), label//": nsd")
  CALL OK(ALL(facets%xiDimension .EQ. 2), label//": xiDimension")

  DO ii = 1, 5
    tedges = MERGE(3, 4, ii .EQ. 1 .OR. ii .EQ. 5)
    isok = ALL(facets(ii)%entityCounts .EQ. [tnodes(ii), tedges, 1, 0])
    CALL OK(isok, label//": entity counts")

    isok = ALLOCATED(facets(ii)%xij)
    IF (isok) isok = SIZE(facets(ii)%xij, 2) .EQ. tnodes(ii)
    CALL OK(isok, label//": xij size")

    isok = ALLOCATED(facets(ii)%topology)
    IF (isok) isok = SIZE(facets(ii)%topology) .EQ. tnodes(ii) + tedges + 1
    CALL OK(isok, label//": topology size")
  END DO
END SUBROUTINE CheckFacets

! Checks the nodes of the surface, the last topology entry of a facet
SUBROUTINE CheckSurface(iface, nptrs, label)
  INTEGER(I4B), INTENT(IN) :: iface
  !! Facet number
  INTEGER(I4B), INTENT(IN) :: nptrs(:)
  !! Expected node numbers
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the check
  INTEGER(I4B) :: n
  LOGICAL :: isok

  isok = ALLOCATED(facets(iface)%topology)
  IF (isok) THEN
    n = SIZE(facets(iface)%topology)
    isok = SIZE(facets(iface)%topology(n)%nptrs) .EQ. SIZE(nptrs)
    IF (isok) isok = ALL(facets(iface)%topology(n)%nptrs .EQ. nptrs)
  END IF
  CALL OK(isok, label)
END SUBROUTINE CheckSurface

END PROGRAM main

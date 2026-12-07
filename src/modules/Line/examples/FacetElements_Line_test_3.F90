!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: A second call of FacetElements_Line overwrites the facets.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE ReferenceLine_Method, ONLY: FacetElements_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(ReferenceLine_) :: ref
TYPE(ReferenceElement_) :: facets(2)

! Test 1: two calls of the overload with elemType and nsd
BLOCK
  CALL FacetElements_Line(elemType=Line2, nsd=1_I4B, ans=facets)
  CALL FacetElements_Line(elemType=Line2, nsd=3_I4B, ans=facets)
  CALL OK(ALL(facets%nsd == 3), "elemType form: second call sets nsd")
  CALL OK(SIZE(facets(1)%topology) == 1 .AND. &
          SIZE(facets(2)%topology) == 1, &
          "elemType form: one topology entry per facet")
  CALL OK(ALL(facets(1)%topology(1)%nptrs == [1]) .AND. &
          ALL(facets(2)%topology(1)%nptrs == [2]), &
          "elemType form: facet j is vertex j")
END BLOCK

! Test 2: the overload with refelem, called on the same facets
BLOCK
  ref = ReferenceLine(nsd=2_I4B, domainName="BIUNIT")
  CALL FacetElements_Line(refelem=ref, ans=facets)
  CALL FacetElements_Line(refelem=ref, ans=facets)
  CALL OK(ALL(facets%nsd == 2), "refelem form: nsd from refelem")
  CALL OK(ALL(facets%name == Point1), "refelem form: facets are Point1")
  CALL OK(SIZE(facets(1)%topology) == 1 .AND. &
          SIZE(facets(2)%topology) == 1, &
          "refelem form: one topology entry per facet")
END BLOCK

END PROGRAM main

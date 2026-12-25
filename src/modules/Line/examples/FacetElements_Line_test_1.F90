!> author: Vikas Sharma, Ph.D.
! date: 2026-11-20
! summary: Facet elements of a reference line built from the line itself.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE ReferenceLine_Method, ONLY: FacetElements_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(ReferenceLine_) :: ref
TYPE(ReferenceElement_) :: facets(2)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: DefaultRefCoord_Line(3, 2) = &
                        RESHAPE([-1, 0, 0, 1, 0, 0], [3, 2])

ref = ReferenceLine(nsd=2_I4B, domainName="BIUNIT")
CALL FacetElements_Line(refelem=ref, ans=facets)

! Test 1: both facets are point elements of order zero
BLOCK
  CALL OK(ALL(facets%name .EQ. Point1), "Facets are Point1 elements")
  CALL OK(ALL(facets%order .EQ. 0), "Facet order is zero")
  CALL OK(ALL(facets%xiDimension .EQ. 0), "Facet xiDimension is zero")
END BLOCK

! Test 2: facet node pointers come from the line topology
BLOCK
  CALL OK(ALL(facets(1)%topology(1)%nptrs .EQ. [1]), "Facet 1 is node 1")
  CALL OK(ALL(facets(2)%topology(1)%nptrs .EQ. [2]), "Facet 2 is node 2")
END BLOCK

! Test 3: facets keep the spatial dimension of the line
BLOCK
  CALL OK(ALL(facets%nsd .EQ. 2), "Facets keep nsd of the line")
END BLOCK

! Test 4: entity counts of a point element
BLOCK
  CALL OK(ALL(facets(1)%entityCounts .EQ. [1, 0, 0, 0]) .AND. &
          ALL(facets(2)%entityCounts .EQ. [1, 0, 0, 0]), &
          "Point facets have one node and no other entity")
END BLOCK

! Test 5: facet coordinates are the default line end points
BLOCK
  CALL OK(ALL(SHAPE(facets(1)%xij) .EQ. [3, 1]), "Facet xij is 3 by 1")
  CALL OK(MAXVAL(ABS(facets(1)%xij(:, 1) - &
                     DefaultRefCoord_Line(:, 1))) .LT. tol, &
          "Facet 1 sits at the first end point")
  CALL OK(MAXVAL(ABS(facets(2)%xij(:, 1) - &
                     DefaultRefCoord_Line(:, 2))) .LT. tol, &
          "Facet 2 sits at the second end point")
END BLOCK

END PROGRAM main

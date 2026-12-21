!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing HighorderElement_Triangle for order 1

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle3
USE ReferenceTriangle_Method, ONLY: HighorderElement_Triangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: ref
TYPE(ReferenceElement_) :: obj
INTEGER(I4B) :: ii, tsize

ref = ReferenceTriangle(nsd=2_I4B, domainName="UNIT")

CALL HighorderElement_Triangle(refelem=ref, order=1_I4B, obj=obj, &
                               ipType=Equidistance)

! Test 1: the nodes are the vertices of the reference triangle
CALL OK(ALL(SHAPE(obj%xij) .EQ. [2, 3]), "three nodes")
CALL OK(MAXVAL(ABS(obj%xij(1:2, 1:3) - ref%xij(1:2, 1:3))) &
        .LT. 1.0E-12_DFP, "nodes are the vertices")

! Test 2: element name and entity counts
CALL OK(obj%name .EQ. Triangle3, "name is Triangle3")
CALL OK(ALL(obj%entityCounts .EQ. [3, 3, 1, 0]), "entity counts")

! Test 3: the topology holds 3 points, 3 edges and 1 cell
tsize = SIZE(obj%topology)
CALL OK(tsize .EQ. 7, "3 points + 3 edges + 1 cell")
CALL OK(ALL(obj%topology(4)%nptrs .EQ. [1, 2]), "edge 1")
CALL OK(ALL(obj%topology(5)%nptrs .EQ. [2, 3]), "edge 2")
CALL OK(ALL(obj%topology(6)%nptrs .EQ. [3, 1]), "edge 3")
CALL OK(ALL([(obj%topology(ii)%name .EQ. Line2, ii=4, 6)]), &
        "edges are Line2")
CALL OK(ALL(obj%topology(7)%nptrs .EQ. [1, 2, 3]), "cell connectivity")
CALL OK(obj%topology(7)%name .EQ. Triangle3, "cell name")

! Test 4: the element stores the type of its points
BLOCK
  CALL HighorderElement_Triangle(refelem=ref, order=2_I4B, obj=obj, &
                                 ipType=GaussLegendreLobatto)
  CALL OK(obj%interpolationPointType .EQ. GaussLegendreLobatto, &
          "Interpolation point type is stored")
END BLOCK

END PROGRAM main

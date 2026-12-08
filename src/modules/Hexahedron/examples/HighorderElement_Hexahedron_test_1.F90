!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing HighorderElement_Hexahedron for orders 1 and 2

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Quadrangle9
USE ReferenceHexahedron_Method, ONLY: HighorderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceHexahedron_) :: ref
TYPE(ReferenceElement_) :: high

ref = ReferenceHexahedron(nsd=3_I4B)

! Test 1: order 1 gives back a linear hexahedron
BLOCK
  CALL HighorderElement_Hexahedron(refelem=ref, order=1_I4B, obj=high, &
                                   ipType=Equidistance)
  CALL OK(high%name .EQ. Hexahedron8, "order 1: name is Hexahedron8")
  CALL OK(ALL(high%entityCounts .EQ. [8, 12, 6, 1]), &
          "order 1: entity counts")
  CALL OK(SIZE(high%xij, 2) .EQ. 8, "order 1: 8 nodes")
END BLOCK

! Test 2: order 2 gives a 27 node hexahedron
BLOCK
  CALL HighorderElement_Hexahedron(refelem=ref, order=2_I4B, obj=high, &
                                   ipType=Equidistance)
  CALL OK(high%name .EQ. Hexahedron27, "order 2: name is Hexahedron27")
  CALL OK(high%order .EQ. 2, "order 2: order is 2")
  CALL OK(TRIM(high%domainName) .EQ. "BIUNIT", "order 2: domain kept")
  CALL OK(ALL(high%entityCounts .EQ. [27, 12, 6, 1]), &
          "order 2: entity counts")
  CALL OK(SIZE(high%xij, 2) .EQ. 27, "order 2: 27 nodes")
  CALL OK(high%interpolationPointType .EQ. Equidistance, &
          "order 2: interpolation point type")
END BLOCK

! Test 3: topology of the 27 node hexahedron
BLOCK
  CALL OK(SIZE(high%topology) .EQ. 46, "order 2: 46 topology entries")
  CALL OK(high%topology(28)%name .EQ. Line3 .AND. &
          ALL(high%topology(28)%nptrs .EQ. [1, 2, 9]), &
          "order 2: edge 1 is 1-2-9")
  CALL OK(high%topology(40)%name .EQ. Quadrangle9 .AND. &
          ALL(high%topology(40)%nptrs .EQ. &
              [1, 4, 3, 2, 10, 14, 12, 9, 21]), &
          "order 2: face 1 has 9 nodes")
  CALL OK(SIZE(high%topology(46)%nptrs) .EQ. 27, &
          "order 2: cell has 27 nodes")
END BLOCK

END PROGRAM main

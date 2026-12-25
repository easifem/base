!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Initiate for ReferenceHexahedron_ with the default
! domain, a domain name and nodal coordinates

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: Initiate
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferenceHexahedron_) :: obj

! Test 1: default domain is BIUNIT
BLOCK
  CALL Initiate(obj=obj, nsd=3_I4B)
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "default: domain BIUNIT")
  CALL OK(ALL(ABS(obj%xij - RefCoord_Hexahedron("BIUNIT")) .LT. tol), &
          "default: biunit coordinates")
  CALL OK(obj%nsd .EQ. 3 .AND. obj%xiDimension .EQ. 3 .AND. &
          obj%order .EQ. 1, "default: nsd, xiDimension and order")
  CALL OK(obj%name .EQ. Hexahedron8, "default: name is Hexahedron8")
  CALL OK(ALL(obj%entityCounts .EQ. [8, 12, 6, 1]), &
          "default: entity counts")
  CALL OK(ASSOCIATED(obj%highOrderElement), &
          "default: highOrderElement is set")
END BLOCK

! Test 2: topology of points, edges, faces and the cell
BLOCK
  CALL OK(SIZE(obj%topology) .EQ. 27, "topology has 27 entries")
  CALL OK(ALL(obj%topology(8)%nptrs .EQ. [8]), "point 8")
  CALL OK(obj%topology(9)%name .EQ. Line2 .AND. &
          ALL(obj%topology(9)%nptrs .EQ. [1, 2]), "edge 1 is 1-2")
  CALL OK(obj%topology(21)%name .EQ. Quadrangle4 .AND. &
          ALL(obj%topology(21)%nptrs .EQ. [1, 4, 3, 2]), &
          "face 1 is 1-4-3-2")
  CALL OK(obj%topology(27)%name .EQ. Hexahedron8 .AND. &
          ALL(obj%topology(27)%nptrs .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
          "cell has nodes 1 to 8")
END BLOCK

! Test 3: domain name is case insensitive
BLOCK
  CALL Initiate(obj=obj, nsd=2_I4B, domainName="unit")
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "domainName: UNIT")
  CALL OK(ALL(ABS(obj%xij - RefCoord_Hexahedron("UNIT")) .LT. tol), &
          "domainName: unit coordinates")
  CALL OK(obj%nsd .EQ. 2, "domainName: nsd is 2")
END BLOCK

! Test 4: the domain is detected from the coordinates
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefCoord_Hexahedron("UNIT")
  CALL Initiate(obj=obj, nsd=3_I4B, xij=xij)
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "xij: unit is detected")

  xij = 2.0_DFP * xij
  CALL Initiate(obj=obj, nsd=3_I4B, xij=xij)
  CALL OK(TRIM(obj%domainName) .EQ. "GENERAL", "xij: general domain")
  CALL OK(ALL(ABS(obj%xij - xij) .LT. tol), "xij: coordinates kept")
END BLOCK

END PROGRAM main

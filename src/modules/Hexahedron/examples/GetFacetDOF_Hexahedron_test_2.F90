!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing GetFacetDOF_Hexahedron with order 0, a facet with an
! order of 0 has no degrees of freedom

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetFacetDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a single facet
BLOCK
  CALL OK(GetFacetDOF_Hexahedron(p=0_I4B, q=0_I4B) .EQ. 0_I4B, &
          "one facet, p=0, q=0: 0")
  CALL OK(GetFacetDOF_Hexahedron(p=0_I4B, q=3_I4B) .EQ. 0_I4B, &
          "one facet, p=0, q=3: 0")
END BLOCK

! Test 2: all six facets
! With p=0, q=3, r=3 only the two yz facets have 4 degrees of freedom each
BLOCK
  INTEGER(I4B) :: n

  CALL OK(GetFacetDOF_Hexahedron(p=0_I4B) .EQ. 0_I4B, "all facets, p=0: 0")
  n = GetFacetDOF_Hexahedron(p=0_I4B, q=3_I4B, r=3_I4B)
  CALL OK(n .EQ. 8_I4B, "all facets, p=0, q=3, r=3: 8")
END BLOCK

END PROGRAM main

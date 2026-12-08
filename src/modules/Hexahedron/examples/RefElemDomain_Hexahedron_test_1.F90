!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing RefElemDomain_Hexahedron, name of the reference
! domain

PROGRAM main
USE HexahedronInterpolationUtility, ONLY: RefElemDomain_Hexahedron
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the reference hexahedron is [-1, 1]^3
BLOCK
  TYPE(String) :: astr

  astr = RefElemDomain_Hexahedron(baseContinuity="H1", &
                                  baseInterpol="LAGRANGE")
  CALL OK(astr%chars() .EQ. "BIUNIT", "H1 Lagrange: BIUNIT")

  astr = RefElemDomain_Hexahedron(baseContinuity="H1", &
                                  baseInterpol="HIERARCHY")
  CALL OK(astr%chars() .EQ. "BIUNIT", "H1 hierarchy: BIUNIT")
END BLOCK

END PROGRAM main

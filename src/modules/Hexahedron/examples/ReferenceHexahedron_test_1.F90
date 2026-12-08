!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing the ReferenceHexahedron constructor function

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferenceHexahedron_) :: obj

! Test 1: default biunit hexahedron
BLOCK
  obj = ReferenceHexahedron(nsd=3_I4B)
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "default: domain BIUNIT")
  CALL OK(obj%name .EQ. Hexahedron8, "default: name is Hexahedron8")
  CALL OK(ALL(obj%entityCounts .EQ. [8, 12, 6, 1]), &
          "default: entity counts")
  CALL OK(SIZE(obj%topology) .EQ. 27, "default: 27 topology entries")
END BLOCK

! Test 2: unit hexahedron by domain name
BLOCK
  obj = ReferenceHexahedron(nsd=3_I4B, domainName="UNIT")
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "UNIT: domain name")
  CALL OK(ALL(ABS(obj%xij - RefCoord_Hexahedron("UNIT")) .LT. tol), &
          "UNIT: coordinates")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ReferenceHexahedron_Pointer, which allocates and
! initiates a pointer

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CLASS(ReferenceHexahedron_), POINTER :: obj

obj => NULL()

! Test 1: the pointer is allocated and holds a biunit hexahedron
BLOCK
  obj => ReferenceHexahedron_Pointer(nsd=3_I4B)
  CALL OK(ASSOCIATED(obj), "pointer is associated")
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "domain BIUNIT")
  CALL OK(obj%name .EQ. Hexahedron8, "name is Hexahedron8")
  CALL OK(obj%nsd .EQ. 3, "nsd is 3")
  DEALLOCATE (obj)
END BLOCK

! Test 2: the pointer takes the given coordinates
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefCoord_Hexahedron("UNIT")
  obj => ReferenceHexahedron_Pointer(nsd=3_I4B, xij=xij)
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "xij: unit is detected")
  CALL OK(ALL(ABS(obj%xij - xij) .LT. tol), "xij: coordinates kept")
  DEALLOCATE (obj)
END BLOCK

END PROGRAM main

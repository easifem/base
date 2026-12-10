!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing Initiate of a reference tetrahedron for any nsd

PROGRAM main
USE BaseType, ONLY: ReferenceTetrahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTetrahedron_Method, ONLY: Initiate
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: nsd = 3
BLOCK
  TYPE(ReferenceTetrahedron_) :: obj
  CALL Initiate(obj=obj, nsd=3_I4B)
  CALL OK(obj%xidimension .EQ. 3 .AND. obj%nsd .EQ. 3, &
          "nsd = 3: dimensions")
END BLOCK

! Test 2: nsd = 2 keeps xidimension = 3 and three rows of vertices
BLOCK
  TYPE(ReferenceTetrahedron_) :: obj
  REAL(DFP) :: x(3, 4)
  CALL Initiate(obj=obj, nsd=2_I4B)
  x = RefCoord_Tetrahedron("UNIT")
  CALL OK(obj%xidimension .EQ. 3, "nsd = 2: xidimension")
  CALL OK(obj%nsd .EQ. 2, "nsd = 2: nsd")
  CALL OK(ALL(SHAPE(obj%xij) .EQ. [3, 4]), "nsd = 2: shape of xij")
  CALL OK(MAXVAL(ABS(obj%xij - x)) .LT. tol, "nsd = 2: vertices")
END BLOCK

! Test 3: nsd = 2 with given vertices still finds the domain name
BLOCK
  TYPE(ReferenceTetrahedron_) :: obj
  CALL Initiate(obj=obj, nsd=2_I4B, xij=RefCoord_Tetrahedron("UNIT"))
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "nsd = 2: UNIT detected")

  CALL Initiate(obj=obj, nsd=2_I4B, xij=RefCoord_Tetrahedron("BIUNIT"))
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "nsd = 2: BIUNIT detected")
END BLOCK

END PROGRAM main

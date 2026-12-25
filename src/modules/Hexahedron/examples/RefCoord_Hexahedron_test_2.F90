!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing RefCoord_Hexahedron with names other than UNIT and
! BIUNIT, which give the biunit hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: biunit(3, 8)

biunit = RefCoord_Hexahedron("BIUNIT")

! Test 1: an unknown name
CALL OK(ALL(ABS(RefCoord_Hexahedron("GENERAL") - biunit) .LT. tol), &
        "GENERAL gives the biunit hexahedron")

! Test 2: an empty name
CALL OK(ALL(ABS(RefCoord_Hexahedron("") - biunit) .LT. tol), &
        "an empty name gives the biunit hexahedron")

END PROGRAM main

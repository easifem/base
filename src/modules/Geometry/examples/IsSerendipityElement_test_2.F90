!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IsSerendipityElement for 3D elements
!
! Description:
!   IsSerendipityElement is true for the incomplete 3D elements
!   Hexahedron20, Prism15 and Pyramid13.

PROGRAM main
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE ReferenceElement_Method, ONLY: IsSerendipityElement
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: serendipity element types
CALL OK(IsSerendipityElement(Hexahedron20), "Hexahedron20")
CALL OK(IsSerendipityElement(Prism15), "Prism15")
CALL OK(IsSerendipityElement(Pyramid13), "Pyramid13")

! Test 2: complete Lagrange element types
CALL OK(.NOT. IsSerendipityElement(Hexahedron27), "Hexahedron27")
CALL OK(.NOT. IsSerendipityElement(Prism18), "Prism18")
CALL OK(.NOT. IsSerendipityElement(Pyramid14), "Pyramid14")

END PROGRAM main

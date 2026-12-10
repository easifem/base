!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing FacetElements_Hexahedron, all six facets against the
! topology of the reference element

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tface = 6
INTEGER(I4B), PARAMETER :: istart = 20
!! 8 points and 12 edges come before the faces in the topology

TYPE(ReferenceHexahedron_) :: ref
TYPE(ReferenceElement_) :: facets(tface)
INTEGER(I4B) :: ii
LOGICAL :: isok

ref = ReferenceHexahedron(nsd=3_I4B)
CALL FacetElements_Hexahedron(refelem=ref, ans=facets)

! Test 1: every facet has its own topology and points
isok = .TRUE.
DO ii = 1, tface
  isok = isok .AND. ALLOCATED(facets(ii)%topology) &
         .AND. ALLOCATED(facets(ii)%xij)
END DO
CALL OK(isok, "all six facets have topology and points")

! Test 2: the cell of facet ii is face ii of the hexahedron
IF (isok) THEN
  DO ii = 1, tface
    isok = isok .AND. ALL(facets(ii)%topology(9)%nptrs .EQ. &
                          ref%topology(istart + ii)%nptrs)
  END DO
END IF
CALL OK(isok, "the cell of facet ii is face ii of the hexahedron")

END PROGRAM main

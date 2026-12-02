!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing FacetTopology_Hexahedron for Hexahedron8 and
! Hexahedron27

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle9
USE ReferenceHexahedron_Method, ONLY: FacetTopology_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii

! Test 1: faces of a linear element with global node numbers 11 to 18
BLOCK
  TYPE(ReferenceTopology_) :: ans(6)

  CALL FacetTopology_Hexahedron(elemType=Hexahedron8, &
                                nptrs=[(ii, ii=11, 18)], ans=ans)
  CALL OK(ALL(ans%name .EQ. Quadrangle4), "Hexahedron8: Quadrangle4")
  CALL OK(ALL(ans%xiDimension .EQ. 2), "Hexahedron8: faces are 2D")
  CALL OK(ALL(ans(1)%nptrs .EQ. [11, 14, 13, 12]), &
          "Hexahedron8: face 1 is 11-14-13-12")
  CALL OK(ALL(ans(6)%nptrs .EQ. [13, 14, 18, 17]), &
          "Hexahedron8: face 6 is 13-14-18-17")
END BLOCK

! Test 2: faces of a 27 node element
BLOCK
  TYPE(ReferenceTopology_) :: ans(6)

  CALL FacetTopology_Hexahedron(elemType=Hexahedron27, &
                                nptrs=[(ii, ii=1, 27)], ans=ans)
  CALL OK(ALL(ans%name .EQ. Quadrangle9), "Hexahedron27: Quadrangle9")
  CALL OK(ALL(ans(1)%nptrs .EQ. [1, 4, 3, 2, 10, 14, 12, 9, 21]), &
          "Hexahedron27: face 1 has 9 nodes")
END BLOCK

END PROGRAM main

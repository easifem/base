!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceConnectivity_Hexahedron for Hexahedron20, and
! the faces of Hexahedron20 and Hexahedron64 elements

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: ReferenceTopology_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle8
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE ReferenceHexahedron_Method, ONLY: FacetTopology_Hexahedron
USE ReferenceHexahedron_Method, ONLY: GetFaceConnectivity_Hexahedron
USE ReferenceHexahedron_Method, ONLY: HighorderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii, con3(16, 6)

! Node numbers of the faces of an order 3 hexahedron
con3 = 0
CALL GetFaceConnectivity_Hexahedron(con=con3, order=3_I4B)

! Test 1: elemType Hexahedron20 leaves out the face centres
BLOCK
  INTEGER(I4B) :: con(9, 6), nrow, ncol

  con = -1
  CALL GetFaceConnectivity_Hexahedron(con=con, nrow=nrow, ncol=ncol, &
                                      elemType=Hexahedron20)
  CALL OK(ALL([nrow, ncol] .EQ. [8, 6]), "Hexahedron20: con is 8 by 6")
  CALL OK(ALL(con(1:8, 1) .EQ. [1, 4, 3, 2, 10, 14, 12, 9]), &
          "Hexahedron20: face 1 nodes")
  CALL OK(ALL(con(9, :) .EQ. -1), "Hexahedron20: row 9 is not used")
END BLOCK

! Test 2: facet topology of Hexahedron64
BLOCK
  TYPE(ReferenceTopology_) :: ans(6)

  CALL FacetTopology_Hexahedron(elemType=Hexahedron64, &
                                nptrs=[(ii, ii=1, 64)], ans=ans)
  CALL OK(ALL(ans%name .EQ. Quadrangle16), "Hexahedron64: Quadrangle16")
  DO ii = 1, 6
    CALL OK(ALL(ans(ii)%nptrs .EQ. con3(:, ii)), &
            "Hexahedron64: nodes of the face")
  END DO
END BLOCK

! Test 3: facet elements of Hexahedron20 have 8 points
BLOCK
  TYPE(ReferenceElement_) :: ans(6)

  CALL FacetElements_Hexahedron(elemType=Hexahedron20, nsd=3_I4B, ans=ans)
  CALL OK(ALL(ans%name .EQ. Quadrangle8), "Hexahedron20: Quadrangle8")
  CALL OK(SIZE(ans(1)%xij, 2) .EQ. 8, "Hexahedron20: 8 points in a face")
END BLOCK

! Test 4: the faces of an order 3 element. The 64 points and the 12 edges
! come before the faces in the topology.
BLOCK
  TYPE(ReferenceHexahedron_) :: ref
  TYPE(ReferenceElement_) :: high

  ref = ReferenceHexahedron(nsd=3_I4B)
  CALL HighorderElement_Hexahedron( &
    refelem=ref, order=3_I4B, obj=high, &
    ipType=TypeInterpolationOpt%Equidistance)
  DO ii = 1, 6
    CALL OK(ALL(high%topology(76 + ii)%nptrs .EQ. con3(:, ii)), &
            "order 3 element: nodes of the face")
  END DO
  CALL OK(ALL(con3 .GE. 1), "order 3: no node is 0")
END BLOCK

END PROGRAM main

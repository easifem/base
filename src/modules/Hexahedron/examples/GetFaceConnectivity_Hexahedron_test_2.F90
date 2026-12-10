!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceConnectivity_Hexahedron for order 2, with and
! without the face centres

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle8
USE ReferenceHexahedron_Method, ONLY: FacetTopology_Hexahedron
USE ReferenceHexahedron_Method, ONLY: GetEdgeConnectivity_Hexahedron
USE ReferenceHexahedron_Method, ONLY: GetFaceConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii

! Test 1: node 4 + k of a face is the middle node of its edge k
BLOCK
  INTEGER(I4B) :: con(9, 6), edge(3, 12)
  INTEGER(I4B) :: nrow, ncol, iface, k, v1, v2, iedge
  LOGICAL :: isok

  CALL GetEdgeConnectivity_Hexahedron(con=edge, order=2_I4B)
  CALL GetFaceConnectivity_Hexahedron(con=con, order=2_I4B, nrow=nrow, &
                                      ncol=ncol)
  CALL OK(nrow .EQ. 9 .AND. ncol .EQ. 6, "order 2: con is 9 by 6")

  isok = .TRUE.
  DO iface = 1, 6
    DO k = 1, 4
      v1 = con(k, iface)
      v2 = con(MOD(k, 4) + 1, iface)
      DO iedge = 1, 12
        IF (edge(1, iedge) .EQ. MIN(v1, v2) .AND. &
            edge(2, iedge) .EQ. MAX(v1, v2)) THEN
          isok = isok .AND. con(4 + k, iface) .EQ. edge(3, iedge)
        END IF
      END DO
    END DO
  END DO
  CALL OK(isok, "order 2: edge nodes agree with the edges")
  CALL OK(ALL(con(9, :) .EQ. [(ii, ii=21, 26)]), &
          "order 2: face centres are 21 to 26")
END BLOCK

! Test 2: 8 rows, only the edge nodes and not the face centres
BLOCK
  INTEGER(I4B) :: con(8, 6), nrow

  CALL GetFaceConnectivity_Hexahedron(con=con, order=2_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 8, "8 rows: nrow is 8")
  CALL OK(ALL(con(:, 6) .EQ. [3, 4, 8, 7, 14, 16, 20, 15]), &
          "8 rows: face 6 nodes")
END BLOCK

! Test 3: faces of a 20 node element
BLOCK
  TYPE(ReferenceTopology_) :: ans(6)

  CALL FacetTopology_Hexahedron(elemType=Hexahedron20, &
                                nptrs=[(ii, ii=1, 20)], ans=ans)
  CALL OK(ALL(ans%name .EQ. Quadrangle8), "Hexahedron20: Quadrangle8")
  CALL OK(ALL(ans(1)%nptrs .EQ. [1, 4, 3, 2, 10, 14, 12, 9]), &
          "Hexahedron20: face 1 has 8 nodes")
END BLOCK

END PROGRAM main

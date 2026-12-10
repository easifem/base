!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceConnectivity_Tetrahedron for orders 1 to 7

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE ReferenceTetrahedron_Method, ONLY: GetFaceConnectivity_Tetrahedron
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxOrder = 7

! Test 1: cubic element
! Edge nodes: 5,6=(1,2), 7,8=(1,3), 9,10=(1,4), 11,12=(2,3),
! 13,14=(2,4), 15,16=(3,4). Nodes 17 to 20 are the face centers.
BLOCK
  INTEGER(I4B) :: con(10, 4), nrow, ncol
  con = 0
  CALL GetFaceConnectivity_Tetrahedron(con=con, order=3_I4B, nrow=nrow, &
                                       ncol=ncol)
  CALL OK(nrow .EQ. 10 .AND. ncol .EQ. 4, "order 3: 10 rows and 4 faces")
  CALL OK(ALL(con(:, 1) .EQ. [1, 3, 2, 7, 8, 12, 11, 6, 5, 17]), &
          "order 3: face 1")
  CALL OK(ALL(con(:, 2) .EQ. [1, 2, 4, 5, 6, 13, 14, 10, 9, 18]), &
          "order 3: face 2")
  CALL OK(ALL(con(:, 3) .EQ. [1, 4, 3, 9, 10, 16, 15, 8, 7, 19]), &
          "order 3: face 3")
  CALL OK(ALL(con(:, 4) .EQ. [2, 3, 4, 11, 12, 15, 16, 14, 13, 20]), &
          "order 3: face 4")
END BLOCK

! Test 2: the face nodes are at the points of a Lagrange triangle
! The points of the triangle are mapped to the three vertices of a face.
BLOCK
  INTEGER(I4B) :: con(36, 4), nrow, ncol, order, iface, ii
  REAL(DFP) :: x(3), v(3, 3)
  REAL(DFP), ALLOCATABLE :: tet(:, :), tri(:, :)
  LOGICAL :: isok

  DO order = 1, maxOrder
    con = 0
    CALL GetFaceConnectivity_Tetrahedron(con=con, order=order, nrow=nrow, &
                                         ncol=ncol)
    isok = nrow .EQ. (order + 1) * (order + 2) / 2 .AND. ncol .EQ. 4

    tet = InterpolationPoint_Tetrahedron(order=order, ipType=Equidistance, &
                                         layout="VEFC")
    tri = InterpolationPoint_Triangle(order=order, ipType=Equidistance, &
                                      layout="VEFC")

    isok = isok .AND. ALL(con(1:nrow, :) .GE. 1) .AND. &
           ALL(con(1:nrow, :) .LE. SIZE(tet, 2))

    IF (isok) THEN
      DO iface = 1, 4
        v = tet(1:3, con(1:3, iface))
        DO ii = 1, nrow
          x = v(:, 1) + tri(1, ii) * (v(:, 2) - v(:, 1)) &
              + tri(2, ii) * (v(:, 3) - v(:, 1))
          isok = isok .AND. &
                 ALL(ABS(x - tet(1:3, con(ii, iface))) .LT. 1.0E-10_DFP)
        END DO
      END DO
    END IF

    CALL OK(isok, "order "//ToString(order)//": face nodes")
  END DO
END BLOCK

END PROGRAM main

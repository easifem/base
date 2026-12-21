!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetFaceConnectivity_Prism gives all nodes of high-order faces
!
! The nodes of each face are compared with the equidistant points of a
! triangle or a quadrangle that has the vertices of the face. So the test
! checks the node numbers and their order.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE QuadrangleInterpolationUtility, ONLY: EquidistancePoint_Quadrangle
USE ReferencePrism_Method, ONLY: GetFaceConnectivity_Prism
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: order

! Test 1: nodes of each face for orders 1 to 7
DO order = 1, 7
  CALL CheckOrder(order)
END DO

! Test 2: node numbers of order 3
BLOCK
  INTEGER(I4B) :: con(16, 5), nrow
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, order=3_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 16, "order 3: nrow is 16")
  CALL OK(con(10, 1) .EQ. 25, "order 3: inner node of face 1")
  CALL OK(con(10, 5) .EQ. 26, "order 3: inner node of face 5")
  CALL OK(ALL(con(13:16, 3) .EQ. [27, 28, 29, 30]), &
          "order 3: inner nodes of face 3")
  CALL OK(ALL(con(13:16, 4) .EQ. [31, 32, 33, 34]), &
          "order 3: inner nodes of face 4")
  CALL OK(ALL(con(13:16, 2) .EQ. [35, 36, 37, 38]), &
          "order 3: inner nodes of face 2")
END BLOCK

! Test 3: nodes that do not fit in con are dropped
BLOCK
  INTEGER(I4B) :: con(14, 5), full(16, 5), nrow
  CALL GetFaceConnectivity_Prism(con=full, order=3_I4B)
  CALL GetFaceConnectivity_Prism(con=con, order=3_I4B, nrow=nrow)
  CALL OK(nrow .EQ. 14, "short con: nrow is 14")
  CALL OK(ALL(con .EQ. full(1:14, :)), "short con: same first rows")
END BLOCK

CONTAINS

! Compares the face nodes with the points of a triangle or a quadrangle
SUBROUTINE CheckOrder(p)
  INTEGER(I4B), INTENT(IN) :: p
  !! order of the prism

  INTEGER(I4B) :: con((p + 1)**2, 5), iface, n, nrow, ncol
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  LOGICAL :: isok
  CHARACTER(1) :: str

  WRITE (str, "(I1)") p
  con = -1
  CALL GetFaceConnectivity_Prism(con=con, order=p, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. SIZE(con, 1) .AND. ncol .EQ. 5, &
          "order "//str//": nrow and ncol")

  x = EquidistancePoint_Prism(order=p)
  isok = .TRUE.
  face_loop: DO iface = 1, 5
    IF (iface .EQ. 1 .OR. iface .EQ. 5) THEN
      y = EquidistancePoint_Triangle(order=p, xij=x(:, con(1:3, iface)))
    ELSE
      y = EquidistancePoint_Quadrangle(order=p, xij=x(:, con(1:4, iface)))
    END IF
    n = SIZE(y, 2)
    isok = isok .AND. ALL(con(1:n, iface) .GE. 1)
    IF (.NOT. isok) EXIT face_loop
    isok = ALL(ABS(x(:, con(1:n, iface)) - y) .LT. tol) &
           .AND. ALL(con(n + 1:, iface) .EQ. 0)
    IF (.NOT. isok) EXIT face_loop
  END DO face_loop
  CALL OK(isok, "order "//str//": nodes of the faces")
END SUBROUTINE CheckOrder

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing EquidistancePoint_Prism and its node layout
!
! The points follow the VEFC layout: vertices, edges, faces, cell.
! The edge and face nodes agree with GetEdgeConnectivity_Prism and
! GetFaceConnectivity_Prism.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism_
USE PrismInterpolationUtility, ONLY: LagrangeDOF_Prism
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
USE ReferencePrism_Method, ONLY: GetFaceConnectivity_Prism
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: order 1 gives the vertices of the unit prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint_Prism(order=1_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 6]), "order 1: shape is (3, 6)")
  CALL OK(ALL(ABS(x - RefCoord_Prism("UNIT")) .LT. tol), &
          "order 1: vertices of the unit prism")
END BLOCK

! Test 2: order 2 gives the nodes of Prism18
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint_Prism(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 18]), "order 2: shape is (3, 18)")
  CALL OK(Near(x(:, 7), [0.5_DFP, 0.0_DFP, 0.0_DFP]), "order 2: node 7")
  CALL OK(Near(x(:, 8), [0.0_DFP, 0.5_DFP, 0.0_DFP]), "order 2: node 8")
  CALL OK(Near(x(:, 9), [0.0_DFP, 0.0_DFP, 0.5_DFP]), "order 2: node 9")
  CALL OK(Near(x(:, 15), [0.5_DFP, 0.5_DFP, 1.0_DFP]), "order 2: node 15")
  CALL OK(Near(x(:, 16), [0.5_DFP, 0.0_DFP, 0.5_DFP]), &
          "order 2: node 16, centre of face 3")
  CALL OK(Near(x(:, 17), [0.0_DFP, 0.5_DFP, 0.5_DFP]), &
          "order 2: node 17, centre of face 4")
  CALL OK(Near(x(:, 18), [0.5_DFP, 0.5_DFP, 0.5_DFP]), &
          "order 2: node 18, centre of face 2")
END BLOCK

! Test 3: order 3, edge nodes run from the lower to the higher vertex
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: con(4, 9), iedge, ii
  LOGICAL :: isok
  x = EquidistancePoint_Prism(order=3_I4B)
  CALL OK(SIZE(x, 2) .EQ. 40, "order 3: 40 points")
  CALL GetEdgeConnectivity_Prism(con=con, order=3_I4B)
  isok = .TRUE.
  DO iedge = 1, 9
    DO ii = 1, 2
      isok = isok .AND. Near(x(:, con(2 + ii, iedge)), &
                             x(:, con(1, iedge)) + ii / 3.0_DFP &
                             * (x(:, con(2, iedge)) - x(:, con(1, iedge))))
    END DO
  END DO
  CALL OK(isok, "order 3: edge nodes match GetEdgeConnectivity_Prism")
END BLOCK

! Test 4: order 3, face nodes lie on their faces
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: con(12, 5), nrow
  x = EquidistancePoint_Prism(order=3_I4B)
  CALL GetFaceConnectivity_Prism(con=con, order=3_I4B, nrow=nrow)
  CALL OK(ALL(ABS(x(3, con(1:9, 1))) .LT. tol), "order 3: face 1 at z = 0")
  CALL OK(ALL(ABS(x(2, con(1:12, 3))) .LT. tol), "order 3: face 3 at y = 0")
  ! nodes inside the faces: 1 on each triangle, 4 on each quadrangle
  CALL OK(Near(x(:, 25), [1.0_DFP, 1.0_DFP, 0.0_DFP] / 3.0_DFP), &
          "order 3: node 25 inside face 1")
  CALL OK(Near(x(:, 26), [1.0_DFP, 1.0_DFP, 3.0_DFP] / 3.0_DFP), &
          "order 3: node 26 inside face 5")
  CALL OK(Near(x(:, 27), [1.0_DFP, 0.0_DFP, 1.0_DFP] / 3.0_DFP), &
          "order 3: node 27, first node of face 3")
  CALL OK(Near(x(:, 28), [2.0_DFP, 0.0_DFP, 1.0_DFP] / 3.0_DFP), &
          "order 3: node 28, second node of face 3")
  CALL OK(Near(x(:, 31), [0.0_DFP, 1.0_DFP, 1.0_DFP] / 3.0_DFP), &
          "order 3: node 31, first node of face 4")
  CALL OK(Near(x(:, 35), [2.0_DFP, 1.0_DFP, 1.0_DFP] / 3.0_DFP), &
          "order 3: node 35, first node of face 2")
  CALL OK(Near(x(:, 39), [1.0_DFP, 1.0_DFP, 1.0_DFP] / 3.0_DFP), &
          "order 3: node 39, first node of the cell")
END BLOCK

! Test 5: order 4, all points are distinct and inside the prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok
  x = EquidistancePoint_Prism(order=4_I4B)
  CALL OK(SIZE(x, 2) .EQ. LagrangeDOF_Prism(order=4_I4B), &
          "order 4: number of points")
  isok = .TRUE.
  DO ii = 1, SIZE(x, 2)
    DO jj = ii + 1, SIZE(x, 2)
      IF (Near(x(:, ii), x(:, jj))) isok = .FALSE.
    END DO
  END DO
  CALL OK(isok, "order 4: points are distinct")
  CALL OK(ALL(x .GE. -tol) .AND. ALL(x(1, :) + x(2, :) .LE. 1.0_DFP + tol) &
          .AND. ALL(x(3, :) .LE. 1.0_DFP + tol), &
          "order 4: points are inside the unit prism")
END BLOCK

! Test 6: xij maps the points to the biunit prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  x = EquidistancePoint_Prism(order=3_I4B)
  y = EquidistancePoint_Prism(order=3_I4B, xij=RefCoord_Prism("BIUNIT"))
  CALL OK(ALL(ABS(y - (2.0_DFP * x - 1.0_DFP)) .LT. tol), &
          "biunit prism: points are 2 x - 1")
END BLOCK

! Test 7: the subroutine gives the same points
BLOCK
  REAL(DFP) :: ans(3, 40)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol
  x = EquidistancePoint_Prism(order=3_I4B)
  CALL EquidistancePoint_Prism_(order=3_I4B, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 40, "subroutine: nrow and ncol")
  CALL OK(ALL(ABS(ans - x) .LT. tol), "subroutine: same points")
END BLOCK

CONTAINS

! True if the points a and b are equal within tol
PURE FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! first point
  REAL(DFP), INTENT(IN) :: b(:)
  !! second point
  LOGICAL :: ans
  !! true if the points are equal
  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Near

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Testing BlythPozrikidis_Tetrahedron and its subroutine form

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: BlythPozLegendre
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: BlythPozrikidis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: BlythPozrikidis_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: LagrangeEvalAll_Tetrahedron
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 4)
INTEGER(I4B) :: p

xij(:, 1) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 2) = [3.0_DFP, 1.0_DFP, 0.5_DFP]
xij(:, 3) = [1.0_DFP, 5.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 2.0_DFP]

! Test 1: symmetry leaves one possible answer for orders 0 to 2
CALL CheckLowOrder(0)
CALL CheckLowOrder(1)
CALL CheckLowOrder(2)

! Test 2: edges carry the one-dimensional points, and the set of nodes
! does not change when two barycentric coordinates are swapped
DO p = 3, 8
  CALL CheckEdge(p, GaussLegendreLobatto, "GLL")
  CALL CheckEdge(p, GaussChebyshevLobatto, "GCL")
  CALL CheckSymmetry(p)
END DO

! Test 3: the four cell nodes of order 5, from the closed form
BLOCK
  REAL(DFP), ALLOCATABLE :: nodes(:, :)
  REAL(DFP) :: d, big, small

  nodes = BlythPozrikidis_Tetrahedron(order=5_I4B, &
                                      ipType=GaussLegendreLobatto, &
                                      layout="VEFC")
  ! d is v(3) - v(2), v are the Lobatto points of order 5 on [0, 1]
  d = 0.5_DFP * (SQRT(1.0_DFP / 3.0_DFP + 2.0_DFP * SQRT(7.0_DFP) &
                      / 21.0_DFP) &
                 - SQRT(1.0_DFP / 3.0_DFP - 2.0_DFP * SQRT(7.0_DFP) &
                        / 21.0_DFP))
  big = (1.0_DFP + 3.0_DFP * d) / 4.0_DFP
  small = (1.0_DFP - d) / 4.0_DFP
  CALL OK(ABS(MAXVAL(nodes(:, 53:56)) - big) .LT. tol &
          .AND. ABS(MINVAL(nodes(:, 53:56)) - small) .LT. tol, &
          "order 5: cell nodes")
  CALL OK(ALL(ABS(nodes(:, 53:56) - big) .LT. tol &
              .OR. ABS(nodes(:, 53:56) - small) .LT. tol), &
          "order 5: no other coordinate")
END BLOCK

! Test 4: function and subroutine agree, and xij is an affine map
BLOCK
  REAL(DFP), ALLOCATABLE :: nodes(:, :), unit(:, :)
  REAL(DFP) :: ans(4, 40), expected(3, 35)
  INTEGER(I4B) :: nrow, ncol, ii

  nodes = BlythPozrikidis_Tetrahedron(order=4_I4B, &
                                      ipType=GaussLegendreLobatto, &
                                      layout="VEFC", xij=xij)
  unit = BlythPozrikidis_Tetrahedron(order=4_I4B, &
                                     ipType=GaussLegendreLobatto, &
                                     layout="VEFC")
  ans = -9.0_DFP
  CALL BlythPozrikidis_Tetrahedron_(order=4_I4B, &
                                    ipType=GaussLegendreLobatto, &
                                    ans=ans, nrow=nrow, ncol=ncol, &
                                    layout="VEFC", xij=xij)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 35, "order 4: size")
  CALL OK(MAXVAL(ABS(nodes - ans(1:3, 1:35))) .LT. tol, &
          "order 4: same nodes")
  CALL OK(ALL(ans(4, :) .EQ. -9.0_DFP) &
          .AND. ALL(ans(:, 36:) .EQ. -9.0_DFP), &
          "order 4: the rest of ans does not change")

  DO ii = 1, 35
    expected(:, ii) = (1.0_DFP - SUM(unit(:, ii))) * xij(:, 1) &
                      + MATMUL(xij(:, 2:4), unit(:, ii))
  END DO
  CALL OK(MAXVAL(ABS(nodes - expected)) .LT. tol, "order 4: xij map")

  nodes = InterpolationPoint_Tetrahedron(order=4_I4B, &
                                         ipType=BlythPozLegendre, &
                                         layout="VEFC")
  CALL OK(MAXVAL(ABS(nodes - unit)) .LT. tol, &
          "order 4: InterpolationPoint_Tetrahedron, BlythPozLegendre")
END BLOCK

! Test 5: the "INCREASING" layout has the same nodes in another order
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :), b(:, :)

  a = BlythPozrikidis_Tetrahedron(order=5_I4B, &
                                  ipType=GaussLegendreLobatto, &
                                  layout="VEFC")
  b = BlythPozrikidis_Tetrahedron(order=5_I4B, &
                                  ipType=GaussLegendreLobatto, &
                                  layout="INCREASING")
  CALL OK(SameSet(a, b), "order 5: INCREASING has the same nodes")
  CALL OK(ALL(ABS(b(:, 1)) .LT. tol) .AND. &
          ALL(ABS(b(:, 56) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "order 5: INCREASING, first and last node")
END BLOCK

! Test 6: the Lebesgue constant is below the one of equidistant nodes
CALL CheckLebesgue(6)
CALL CheckLebesgue(8)

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CheckLowOrder(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  REAL(DFP), ALLOCATABLE :: nodes(:, :), expected(:, :)

  nodes = BlythPozrikidis_Tetrahedron(order=order, &
                                      ipType=GaussLegendreLobatto, &
                                      layout="VEFC", xij=xij)
  expected = InterpolationPoint_Tetrahedron(order=order, &
                                            ipType=Equidistance, &
                                            layout="VEFC", xij=xij)
  CALL OK(ALL(SHAPE(nodes) .EQ. SHAPE(expected)), &
          "order "//ToString(order)//": shape")
  CALL OK(MAXVAL(ABS(nodes - expected)) .LT. tol, &
          "order "//ToString(order)//": nodes")
END SUBROUTINE CheckLowOrder

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CheckEdge(order, ipType, name)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! family of the one-dimensional points
  CHARACTER(*), INTENT(IN) :: name
  !! name of the family
  REAL(DFP), ALLOCATABLE :: nodes(:, :), v(:)

  nodes = BlythPozrikidis_Tetrahedron(order=order, ipType=ipType, &
                                      layout="VEFC")
  v = InterpolationPoint_Line(order=order, ipType=ipType, &
                              xij=[0.0_DFP, 1.0_DFP], layout="INCREASING")
  CALL OK(MAXVAL(ABS(nodes(1, 5:3 + order) - v(2:order))) .LT. tol &
          .AND. ALL(ABS(nodes(2:3, 5:3 + order)) .LT. tol), &
          "order "//ToString(order)//", "//name//": first edge")
END SUBROUTINE CheckEdge

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CheckSymmetry(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  REAL(DFP), ALLOCATABLE :: a(:, :), b(:, :)

  a = BlythPozrikidis_Tetrahedron(order=order, &
                                  ipType=GaussLegendreLobatto, &
                                  layout="VEFC")
  CALL OK(MINVAL(a) .GT. -tol &
          .AND. MAXVAL(SUM(a, 1)) .LT. 1.0_DFP + tol, &
          "order "//ToString(order)//": nodes are inside")

  ! x <-> y, then x <-> z, then x <-> 1 - x - y - z
  b = a([2, 1, 3], :)
  CALL OK(SameSet(a, b), "order "//ToString(order)//": swap x, y")
  b = a([3, 2, 1], :)
  CALL OK(SameSet(a, b), "order "//ToString(order)//": swap x, z")
  b = a
  b(1, :) = 1.0_DFP - SUM(a, 1)
  CALL OK(SameSet(a, b), "order "//ToString(order)//": swap x, 1-x-y-z")
END SUBROUTINE CheckSymmetry

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

FUNCTION SameSet(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  !! two lists of nodes, one node per column
  LOGICAL :: ans
  !! true if each node of `a` is exactly one node of `b`
  INTEGER(I4B) :: ii, jj, n

  ans = SIZE(a, 2) .EQ. SIZE(b, 2)
  DO ii = 1, SIZE(a, 2)
    n = 0
    DO jj = 1, SIZE(b, 2)
      IF (MAXVAL(ABS(a(:, ii) - b(:, jj))) .LT. 1.0E-10_DFP) n = n + 1
    END DO
    ans = ans .AND. n .EQ. 1
  END DO
END FUNCTION SameSet

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CheckLebesgue(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  REAL(DFP) :: blyth, equi

  blyth = Lebesgue(order, BlythPozLegendre)
  equi = Lebesgue(order, Equidistance)
  CALL OK(blyth .LT. 0.8_DFP * equi, &
          "order "//ToString(order)//": Lebesgue constant "// &
          ToString(blyth)//" < "//ToString(equi))
END SUBROUTINE CheckLebesgue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

FUNCTION Lebesgue(order, ipType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of interpolation points
  REAL(DFP) :: ans
  !! maximum of the Lebesgue function over a fine grid
  REAL(DFP), ALLOCATABLE :: nodes(:, :), x(:, :), phi(:, :)

  nodes = InterpolationPoint_Tetrahedron(order=order, ipType=ipType, &
                                         layout="VEFC")
  x = InterpolationPoint_Tetrahedron(order=20_I4B, ipType=Equidistance, &
                                     layout="INCREASING")
  phi = LagrangeEvalAll_Tetrahedron(order=order, x=x, xij=nodes)
  ans = MAXVAL(SUM(ABS(phi), 2))
END FUNCTION Lebesgue

END PROGRAM main

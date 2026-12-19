!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Testing HeirarchicalBasis_Hexahedron with separate orders for
! each facet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron_
USE HierarchicalPolynomialUtility, ONLY: HierarchicalDOF
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
REAL(DFP) :: xij(3, np)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: equal orders on opposite facets give the result of overload 1
BLOCK
  INTEGER(I4B), PARAMETER :: eo(12) = [1, -1, 1, -1, -1, 1, 1, -1, -1, 1, &
                                       -1, 1]
  INTEGER(I4B), PARAMETER :: fo(3, 6) = RESHAPE([1, 1, 1, -1, 1, -1, &
                             1, -1, 1, -1, -1, -1, 1, 1, -1, -1, -1, 1], &
                                                [3, 6])
  ! facets: xy = (3, 4), xz = (2, 5), yz = (4, 3); row 3 is not used
  INTEGER(I4B), PARAMETER :: faceOrder(3, 6) = RESHAPE([4, 3, 99, &
                             3, 4, 99, 3, 4, 99, 4, 3, 99, 2, 5, 99, &
                             2, 5, 99], [3, 6])
  ! px = 2, 3, 4, 5; py = 3, 4, 5, 2; pz = 4, 5, 2, 3
  INTEGER(I4B), PARAMETER :: edgeOrder(12) = [2, 3, 4, 4, 5, 3, 3, 2, 4, &
                                              5, 2, 5]
  REAL(DFP), ALLOCATABLE :: v1(:, :), v3(:, :)

  v1 = HeirarchicalBasis_Hexahedron(pb1=3, pb2=4, pb3=2, pxy1=3, pxy2=4, &
         pxz1=2, pxz2=5, pyz1=4, pyz2=3, px1=2, px2=3, px3=4, px4=5, &
         py1=3, py2=4, py3=5, py4=2, pz1=4, pz2=5, pz3=2, pz4=3, xij=xij, &
         edgeOrient=eo, faceOrient=fo)
  v3 = HeirarchicalBasis_Hexahedron(cellOrder=[3, 4, 2], &
         faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij, &
         edgeOrient=eo, faceOrient=fo)
  CALL OK(ALL(SHAPE(v1) .EQ. SHAPE(v3)), "same size as overload 1")
  CALL OK(MAXVAL(ABS(v1 - v3)) .LT. tol, "same values as overload 1")
END BLOCK

! Test 2: order 3 cell with one facet and its four edges of order 2
BLOCK
  INTEGER(I4B) :: faceOrder(3, 6), edgeOrder(12), nrow, ncol
  REAL(DFP) :: ans(np, 80)

  faceOrder = 3
  faceOrder(:, 4) = 2
  edgeOrder = 3
  edgeOrder([4, 5, 7, 11]) = 2

  CALL HeirarchicalBasis_Hexahedron_(cellOrder=[3, 3, 3], &
         faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij, ans=ans, &
         nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. np, "one row per point")
  CALL OK(ncol .EQ. 57, "57 functions")
  CALL OK(ncol .EQ. HierarchicalDOF(elemType=Hexahedron, &
                                    cellOrder=[3, 3, 3], &
                                    faceOrder=faceOrder, &
                                    edgeOrder=edgeOrder), &
          "same count as HierarchicalDOF")
END BLOCK

! Test 3: a facet with order 1 in one direction adds no function, and the
! other columns do not change
BLOCK
  INTEGER(I4B) :: faceOrder(2, 6), edgeOrder(12), b
  REAL(DFP), ALLOCATABLE :: full(:, :), less(:, :)

  faceOrder = 3
  edgeOrder = 3
  full = HeirarchicalBasis_Hexahedron(cellOrder=[3, 3, 3], &
           faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij)
  faceOrder(:, 2) = [1, 3]
  less = HeirarchicalBasis_Hexahedron(cellOrder=[3, 3, 3], &
           faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij)

  ! 8 vertex, 24 edge and 4 facet functions come before facet 2
  b = 36
  CALL OK(SIZE(less, 2) .EQ. SIZE(full, 2) - 4, "facet adds no function")
  CALL OK(MAXVAL(ABS(less(:, 1:b) - full(:, 1:b))) .LT. tol, &
          "columns before the facet")
  CALL OK(MAXVAL(ABS(less(:, b + 1:) - full(:, b + 5:))) .LT. tol, &
          "columns after the facet")
END BLOCK

! Test 4: two cells of order 5 and 4 share the physical facet x = 1. This
! facet and its edges have order 4 along y and 3 along z. The shared
! functions must agree in both cells for all 48 local numberings.
BLOCK
  INTEGER(I4B), PARAMETER :: axes(3, 6) = RESHAPE([1, 2, 3, 1, 3, 2, &
                             2, 1, 3, 2, 3, 1, 3, 1, 2, 3, 2, 1], [3, 6])
  INTEGER(I4B) :: ia, is, ii, cellp, sgn(3)
  REAL(DFP) :: shared(np, 16), ref(np, 16), err
  LOGICAL :: first

  first = .TRUE.
  err = 0.0_DFP
  DO cellp = 4, 5
    DO ia = 1, 6
      DO is = 0, 7
        DO ii = 1, 3
          sgn(ii) = MERGE(-1, 1, BTEST(is, ii - 1))
        END DO
        CALL GetShared(axes(:, ia), sgn, cellp, shared)
        IF (first) ref = shared
        first = .FALSE.
        err = MAX(err, MAXVAL(ABS(shared - ref)))
      END DO
    END DO
  END DO
  CALL OK(MAXVAL(ABS(ref)) .GT. 1.0E-3_DFP, "shared functions not zero")
  CALL OK(err .LT. tol, "shared functions agree in both cells")
END BLOCK

CONTAINS

SUBROUTINE GetShared(ax, sg, cellp, shared)
  INTEGER(I4B), INTENT(IN) :: ax(3), sg(3)
  !! local coordinate i is sg(i) times physical coordinate ax(i)
  INTEGER(I4B), INTENT(IN) :: cellp
  !! order of the cell and of the entities that are not shared
  REAL(DFP), INTENT(OUT) :: shared(np, 16)
  !! 3 + 3 + 2 + 2 edge functions and 6 facet functions

  ! global numbers of the physical corners, shared edges as corner pairs
  INTEGER(I4B), PARAMETER :: g(8) = [11, 4, 15, 8, 2, 13, 6, 9]
  INTEGER(I4B), PARAMETER :: se(2, 4) = RESHAPE([2, 3, 6, 7, 2, 6, 3, 7], &
                                                [2, 4])
  INTEGER(I4B), PARAMETER :: first(4) = [0, 3, 6, 8]
  ! orders of the shared entities along the physical axes, x is not used
  INTEGER(I4B), PARAMETER :: ord(3) = [0, 4, 3]

  REAL(DFP) :: rot(3, 3), xl(3), xf(3, np)
  REAL(DFP), ALLOCATABLE :: v(:, :)
  INTEGER(I4B) :: pm(8), edges(2, 12), fcon(4, 6), eo(12), fo(3, 6), &
                  pe(12), pf(2, 6), sorted(4), c(4), ii, jj, col, n

  ! points on the physical facet x = 1
  xf(:, 1) = [1.0_DFP, 0.2_DFP, -0.3_DFP]
  xf(:, 2) = [1.0_DFP, -0.6_DFP, 0.45_DFP]
  xf(:, 3) = [1.0_DFP, 0.7_DFP, 0.8_DFP]

  ! local point = rot * physical point
  rot = 0.0_DFP
  DO ii = 1, 3
    rot(ii, ax(ii)) = REAL(sg(ii), DFP)
  END DO

  ! pm(i) is the physical corner of local corner i
  DO ii = 1, 8
    xl = MATMUL(TRANSPOSE(rot), corner(:, ii))
    DO jj = 1, 8
      IF (ALL(ABS(corner(:, jj) - xl) .LT. 0.5_DFP)) pm(ii) = jj
    END DO
  END DO

  edges = EdgeConnectivity_Hexahedron("Hierarchy", "H1")
  fcon = FacetConnectivity_Hexahedron("Hierarchy", "H1")

  DO ii = 1, 12
    c(1:2) = pm(edges(:, ii))
    eo(ii) = MERGE(-1, 1, g(c(1)) .GT. g(c(2)))
    pe(ii) = cellp
    IF (ALL(corner(1, c(1:2)) .GT. 0.0_DFP)) THEN
      pe(ii) = ord(AxisOf(c(1), c(2)))
    END IF
  END DO

  DO ii = 1, 6
    c = pm(fcon(:, ii))
    CALL FaceShapeMetaData_Quadrangle(face=g(c), sorted_face=sorted, &
                                      faceOrient=fo(:, ii))
    pf(:, ii) = cellp
    IF (ALL(corner(1, c) .GT. 0.0_DFP)) THEN
      pf(:, ii) = [ord(AxisOf(c(1), c(2))), ord(AxisOf(c(1), c(4)))]
    END IF
  END DO

  v = HeirarchicalBasis_Hexahedron(cellOrder=[cellp, cellp, cellp], &
        faceOrder=pf, edgeOrder=pe, xij=MATMUL(rot, xf), edgeOrient=eo, &
        faceOrient=fo)

  shared = 0.0_DFP
  col = 8
  DO ii = 1, 12
    n = pe(ii) - 1
    c(1:2) = pm(edges(:, ii))
    DO jj = 1, 4
      IF (ANY(c(1:2) .EQ. se(1, jj)) .AND. ANY(c(1:2) .EQ. se(2, jj))) THEN
        shared(:, first(jj) + 1:first(jj) + n) = v(:, col + 1:col + n)
      END IF
    END DO
    col = col + n
  END DO

  DO ii = 1, 6
    n = (pf(1, ii) - 1) * (pf(2, ii) - 1)
    IF (ALL(corner(1, pm(fcon(:, ii))) .GT. 0.0_DFP)) THEN
      shared(:, 11:16) = v(:, col + 1:col + n)
    END IF
    col = col + n
  END DO
END SUBROUTINE GetShared

FUNCTION AxisOf(c1, c2) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: c1, c2
  !! two physical corners joined by an edge
  INTEGER(I4B) :: ans
  !! axis along this edge

  ans = MAXLOC(ABS(corner(:, c1) - corner(:, c2)), 1)
END FUNCTION AxisOf

END PROGRAM main

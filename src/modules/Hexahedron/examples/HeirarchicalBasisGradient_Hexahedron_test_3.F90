!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Testing HeirarchicalBasisGradient_Hexahedron with separate
! orders for each facet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: np = 3
REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
INTEGER(I4B), PARAMETER :: eo(12) = [1, -1, 1, -1, -1, 1, 1, -1, -1, 1, &
                                     -1, 1]
REAL(DFP) :: xij(3, np)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: equal orders on opposite facets give the result of overload 1
BLOCK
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
  REAL(DFP), ALLOCATABLE :: g1(:, :, :), g3(:, :, :)

  g1 = HeirarchicalBasisGradient_Hexahedron(pb1=3, pb2=4, pb3=2, pxy1=3, &
         pxy2=4, pxz1=2, pxz2=5, pyz1=4, pyz2=3, px1=2, px2=3, px3=4, &
         px4=5, py1=3, py2=4, py3=5, py4=2, pz1=4, pz2=5, pz3=2, pz4=3, &
         xij=xij, edgeOrient=eo, faceOrient=fo)
  g3 = HeirarchicalBasisGradient_Hexahedron(cellOrder=[3, 4, 2], &
         faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij, &
         edgeOrient=eo, faceOrient=fo)
  CALL OK(ALL(SHAPE(g1) .EQ. SHAPE(g3)), "same size as overload 1")
  CALL OK(MAXVAL(ABS(g1 - g3)) .LT. 1.0E-12_DFP, &
          "same gradient as overload 1")
END BLOCK

! Test 2: different orders on all facets and edges. For each of the eight
! facet codes, the gradient must match the central difference of
! HeirarchicalBasis_Hexahedron. Facet 5 has no function.
BLOCK
  INTEGER(I4B), PARAMETER :: cellOrder(3) = [3, 4, 2]
  INTEGER(I4B), PARAMETER :: faceOrder(2, 6) = RESHAPE([2, 3, 4, 2, 3, 5, &
                             5, 4, 1, 3, 3, 2], [2, 6])
  INTEGER(I4B), PARAMETER :: edgeOrder(12) = [1, 2, 3, 4, 5, 2, 3, 1, 4, &
                                              5, 3, 2]
  ! 8 vertex, 23 edge, 2 + 3 + 8 + 12 + 0 + 2 facet and 6 cell functions
  INTEGER(I4B), PARAMETER :: ndof = 64
  INTEGER(I4B) :: fo(3, 6), ic, ii, k
  REAL(DFP) :: xp(3, np), xm(3, np), err
  REAL(DFP), ALLOCATABLE :: g(:, :, :), vp(:, :), vm(:, :)

  err = 0.0_DFP
  DO ic = 0, 7
    DO ii = 1, 3
      fo(ii, :) = MERGE(-1, 1, BTEST(ic, ii - 1))
    END DO

    g = HeirarchicalBasisGradient_Hexahedron(cellOrder=cellOrder, &
          faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xij, &
          edgeOrient=eo, faceOrient=fo)

    DO k = 1, 3
      xp = xij
      xm = xij
      xp(k, :) = xp(k, :) + h
      xm(k, :) = xm(k, :) - h
      vp = HeirarchicalBasis_Hexahedron(cellOrder=cellOrder, &
             faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xp, &
             edgeOrient=eo, faceOrient=fo)
      vm = HeirarchicalBasis_Hexahedron(cellOrder=cellOrder, &
             faceOrder=faceOrder, edgeOrder=edgeOrder, xij=xm, &
             edgeOrient=eo, faceOrient=fo)
      err = MAX(err, MAXVAL(ABS(g(:, :, k) - (vp - vm) / (2.0_DFP * h))))
    END DO
  END DO
  CALL OK(SIZE(g, 2) .EQ. ndof, "number of functions")
  CALL OK(err .LT. 1.0E-6_DFP, "gradient matches the finite difference")
END BLOCK

END PROGRAM main

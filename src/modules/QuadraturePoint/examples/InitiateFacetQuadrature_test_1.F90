!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing InitiateFacetQuadrature on edges of 2D elements

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE QuadraturePoint_Method, ONLY: InitiateFacetQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: g = 1.0_DFP / SQRT(3.0_DFP)
!! Gauss-Legendre point with two points on [-1, 1]
TYPE(QuadraturePoint_) :: obj, facetQuad
REAL(DFP) :: xijQuad(2, 4), xijTri(2, 3)

! biunit quadrangle, one vertex per column
xijQuad(:, 1) = [-1.0_DFP, -1.0_DFP]
xijQuad(:, 2) = [1.0_DFP, -1.0_DFP]
xijQuad(:, 3) = [1.0_DFP, 1.0_DFP]
xijQuad(:, 4) = [-1.0_DFP, 1.0_DFP]

! unit triangle
xijTri(:, 1) = [0.0_DFP, 0.0_DFP]
xijTri(:, 2) = [1.0_DFP, 0.0_DFP]
xijTri(:, 3) = [0.0_DFP, 1.0_DFP]

! Test 1: quadrangle face 1 (vertex 1 to 2) lies on y = -1
BLOCK
  CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                               localFaceNumber=1_I4B, &
                               elemType=Quadrangle4, &
                               domainName="BIUNIT", order=3_I4B, &
                               quadratureType=qp%GaussLegendre, &
                               xij=xijQuad)

  CALL OK(facetQuad%txi .EQ. 1_I4B, "Facet1 quadrangle: facet txi is 1")
  CALL OK(SIZE(facetQuad%points, 2) .EQ. 2_I4B, &
          "Facet1 quadrangle: two facet points")
  CALL OK(ALL(ABS(facetQuad%points(1, :) - [-g, g]) .LT. tol), &
          "Facet1 quadrangle: facet points on [-1, 1]")

  CALL OK(obj%txi .EQ. 2_I4B, "Facet1 quadrangle: cell txi is 2")
  CALL OK(ALL(ABS(obj%points(1, :) - [-g, g]) .LT. tol), &
          "Facet1 quadrangle: x of cell points")
  CALL OK(ALL(ABS(obj%points(2, :) + 1.0_DFP) .LT. tol), &
          "Facet1 quadrangle: y of cell points is -1")
  CALL OK(ALL(ABS(obj%points(3, :) - facetQuad%points(2, :)) .LT. tol), &
          "Facet1 quadrangle: cell weights are facet weights")
END BLOCK

! Test 2: quadrangle face 2 (vertex 2 to 3) lies on x = 1
BLOCK
  CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                               localFaceNumber=2_I4B, &
                               elemType=Quadrangle4, &
                               domainName="BIUNIT", order=3_I4B, &
                               quadratureType=qp%GaussLegendre, &
                               xij=xijQuad)

  CALL OK(ALL(ABS(obj%points(1, :) - 1.0_DFP) .LT. tol), &
          "Facet1 quadrangle face 2: x of cell points is 1")
  CALL OK(ALL(ABS(obj%points(2, :) - [-g, g]) .LT. tol), &
          "Facet1 quadrangle face 2: y of cell points")
END BLOCK

! Test 3: triangle face 1 (vertex 1 to 2) lies on y = 0
BLOCK
  CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                               localFaceNumber=1_I4B, &
                               elemType=Triangle3, &
                               domainName="UNIT", order=3_I4B, &
                               quadratureType=qp%GaussLegendre, &
                               xij=xijTri)

  CALL OK(SIZE(obj%points, 2) .EQ. 2_I4B, &
          "Facet1 triangle: two cell points")
  CALL OK(ALL(ABS(obj%points(1, :) - 0.5_DFP * (1.0_DFP + [-g, g])) &
              .LT. tol), "Facet1 triangle: x of cell points")
  CALL OK(ALL(ABS(obj%points(2, :)) .LT. tol), &
          "Facet1 triangle: y of cell points is 0")
END BLOCK

! Test 4: the nips version, two points on quadrangle face 1
BLOCK
  TYPE(QuadraturePoint_) :: obj2, facetQuad2

  CALL InitiateFacetQuadrature(obj=obj2, facetQuad=facetQuad2, &
                               localFaceNumber=1_I4B, &
                               elemType=Quadrangle4, &
                               domainName="BIUNIT", nips=[2_I4B], &
                               quadratureType=qp%GaussLegendre, &
                               xij=xijQuad)

  CALL OK(ALLOCATED(obj2%points), "Facet2 quadrangle: points allocated")
  IF (ALLOCATED(obj2%points)) THEN
    CALL OK(SIZE(obj2%points, 2) .EQ. 2_I4B, &
            "Facet2 quadrangle: two cell points")
    CALL OK(ALL(ABS(obj2%points(2, :) + 1.0_DFP) .LT. tol), &
            "Facet2 quadrangle: y of cell points is -1")
  END IF
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing InitiateFacetQuadrature with the number of points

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

! Test 1: same nips in each direction, quadrangle face 1 on y = -1
BLOCK
  TYPE(QuadraturePoint_) :: obj, facetQuad
  LOGICAL :: isok

  CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                               localFaceNumber=1_I4B, &
                               elemType=Quadrangle4, &
                               domainName="BIUNIT", nips=[2_I4B], &
                               quadratureType=qp%GaussLegendre, &
                               xij=xijQuad)

  isok = ALLOCATED(obj%points) .AND. ALLOCATED(facetQuad%points)
  CALL OK(isok, "quadrangle: points allocated")

  IF (isok) THEN
    CALL OK(facetQuad%txi .EQ. 1_I4B, "quadrangle: facet txi is 1")
    CALL OK(SIZE(facetQuad%points, 2) .EQ. 2_I4B, &
            "quadrangle: two facet points")
    CALL OK(ALL(ABS(facetQuad%points(1, :) - [-g, g]) .LT. tol), &
            "quadrangle: facet points on [-1, 1]")
    CALL OK(ALL(ABS(facetQuad%points(2, :) - 1.0_DFP) .LT. tol), &
            "quadrangle: facet weights are 1")

    CALL OK(obj%txi .EQ. 2_I4B, "quadrangle: cell txi is 2")
    CALL OK(ALL(ABS(obj%points(1, :) - [-g, g]) .LT. tol), &
            "quadrangle: x of cell points")
    CALL OK(ALL(ABS(obj%points(2, :) + 1.0_DFP) .LT. tol), &
            "quadrangle: y of cell points is -1")
    CALL OK(ALL(ABS(obj%points(3, :) - 1.0_DFP) .LT. tol), &
            "quadrangle: cell weights are facet weights")
  END IF
END BLOCK

! Test 2: nips per direction, triangle face 1 on y = 0 uses only nipsx
BLOCK
  TYPE(QuadraturePoint_) :: obj, facetQuad
  LOGICAL :: isok

  CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                               localFaceNumber=1_I4B, &
                               elemType=Triangle3, &
                               domainName="UNIT", nipsx=[2_I4B], &
                               nipsy=[3_I4B], nipsz=[4_I4B], &
                               quadratureType1=qp%GaussLegendre, &
                               quadratureType2=qp%GaussLegendre, &
                               quadratureType3=qp%GaussLegendre, &
                               xij=xijTri)

  isok = ALLOCATED(obj%points) .AND. ALLOCATED(facetQuad%points)
  CALL OK(isok, "triangle: points allocated")

  IF (isok) THEN
    CALL OK(SIZE(obj%points, 2) .EQ. 2_I4B, "triangle: two cell points")
    CALL OK(ALL(ABS(obj%points(1, :) - 0.5_DFP * (1.0_DFP + [-g, g])) &
                .LT. tol), "triangle: x of cell points")
    CALL OK(ALL(ABS(obj%points(2, :)) .LT. tol), &
            "triangle: y of cell points is 0")
  END IF
END BLOCK

END PROGRAM main

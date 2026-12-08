!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate from a reference element

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj
TYPE(ReferenceQuadrangle_) :: refElem

refElem = ReferenceQuadrangle(nsd=2_I4B, domainName="BIUNIT")

! Test 1: order and integer quadrature type
BLOCK
  CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
                quadratureType=qp%GaussLegendre)

  CALL OK(SIZE(obj%points, 2) .EQ. 4_I4B, &
          "Initiate5: 2 x 2 points for order 2")
  CALL OK(obj%txi .EQ. SIZE(obj%points, 1) - 1, &
          "Initiate5: txi is SIZE(points, 1) - 1")
  CALL OK(ABS(SUM(obj%points(obj%txi + 1, :)) - 4.0_DFP) .LT. tol, &
          "Initiate5: weights sum to 4")
END BLOCK

! Test 2: nips and integer quadrature type
BLOCK
  CALL Initiate(obj=obj, refElem=refElem, nips=[3_I4B], &
                quadratureType=qp%GaussLegendre)

  CALL OK(SIZE(obj%points, 2) .EQ. 9_I4B, "Initiate6: 3 x 3 points")
  CALL OK(ABS(SUM(obj%points(obj%txi + 1, :)) - 4.0_DFP) .LT. tol, &
          "Initiate6: weights sum to 4")
END BLOCK

! Test 3: order and quadrature type given by name
BLOCK
  TYPE(QuadraturePoint_) :: obj2

  CALL Initiate(obj=obj, refElem=refElem, order=2_I4B, &
                quadratureType="GaussLegendre")
  CALL Initiate(obj=obj2, refElem=refElem, order=2_I4B, &
                quadratureType=qp%GaussLegendre)

  CALL OK(ALL(SHAPE(obj%points) .EQ. SHAPE(obj2%points)), &
          "Initiate3: same shape as Initiate5")
  CALL OK(ALL(ABS(obj%points - obj2%points) .LT. tol), &
          "Initiate3: same points as Initiate5")
END BLOCK

! Test 4: nips and quadrature type given by name
BLOCK
  CALL Initiate(obj=obj, refElem=refElem, nips=[2_I4B], &
                quadratureType="GaussLegendre")

  CALL OK(SIZE(obj%points, 2) .EQ. 4_I4B, "Initiate4: 2 x 2 points")
  CALL OK(ABS(SUM(obj%points(obj%txi + 1, :)) - 4.0_DFP) .LT. tol, &
          "Initiate4: weights sum to 4")
END BLOCK

! Test 5: nips per direction, 2 points in x and 3 points in y
BLOCK
  CALL Initiate(obj=obj, refElem=refElem, nipsx=[2_I4B], &
                nipsy=[3_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)

  CALL OK(SIZE(obj%points, 2) .EQ. 6_I4B, "Initiate8: 2 x 3 points")
  CALL OK(ABS(SUM(obj%points(obj%txi + 1, :)) - 4.0_DFP) .LT. tol, &
          "Initiate8: weights sum to 4")
END BLOCK

END PROGRAM main

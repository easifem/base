!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing Initiate on a line with the unit and biunit domains

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: g = 1.0_DFP / SQRT(3.0_DFP)
!! Gauss-Legendre point with two points on [-1, 1]
REAL(DFP), PARAMETER :: unitPt(2) = 0.5_DFP * (1.0_DFP + [-g, g])
!! the same points on [0, 1]
TYPE(QuadraturePoint_) :: obj

! Test 1: order on the unit line
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="UNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre)

  CALL OK(obj%txi .EQ. 1_I4B, "order UNIT: txi")
  CALL OK(ALL(ABS(obj%points(1, :) - unitPt) .LT. tol), &
          "order UNIT: points on [0, 1]")
  CALL OK(ALL(ABS(obj%points(2, :) - 0.5_DFP) .LT. tol), &
          "order UNIT: weights are 1/2")
END BLOCK

! Test 2: number of points on the unit line, lower case name
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="unit", &
                nips=[2_I4B], quadratureType=qp%GaussLegendre)

  CALL OK(ALL(ABS(obj%points(1, :) - unitPt) .LT. tol), &
          "nips UNIT: points on [0, 1]")
  CALL OK(ALL(ABS(obj%points(2, :) - 0.5_DFP) .LT. tol), &
          "nips UNIT: weights are 1/2")
END BLOCK

! Test 3: the biunit line stays on [-1, 1]
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="BIUNIT", &
                nips=[2_I4B], quadratureType=qp%GaussLegendre)

  CALL OK(ALL(ABS(obj%points(1, :) - [-g, g]) .LT. tol), &
          "nips BIUNIT: points on [-1, 1]")
  CALL OK(ABS(SUM(obj%points(2, :)) - 2.0_DFP) .LT. tol, &
          "nips BIUNIT: weights sum to 2")
END BLOCK

! Test 4: xij takes precedence over domainName
BLOCK
  REAL(DFP) :: xij(1, 2)

  xij(1, :) = [2.0_DFP, 6.0_DFP]
  CALL Initiate(obj=obj, elemType=Line2, domainName="UNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre, xij=xij)

  CALL OK(ALL(ABS(obj%points(1, :) - (4.0_DFP + 2.0_DFP * [-g, g])) &
              .LT. tol), "order xij: points on [2, 6]")
  CALL OK(ABS(SUM(obj%points(2, :)) - 4.0_DFP) .LT. tol, &
          "order xij: weights sum to 4")
END BLOCK

END PROGRAM main

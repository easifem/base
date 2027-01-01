!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Initiate from the names of the continuity and interpolation

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE ElemShapeData_Method, ONLY: Initiate
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: H1 Lagrange on a line, N = (1 -+ xi) / 2
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  TYPE(QuadraturePoint_) :: quad
  TYPE(ReferenceLine_) :: refelem
  REAL(DFP) :: xi(2)

  refelem = ReferenceLine(nsd=1)
  CALL QP_Initiate(obj=quad, elemType=Line2, domainName="BIUNIT", &
                   nips=[2], quadratureType=qpopt%GaussLegendre)
  CALL Initiate(obj=elemsd, quad=quad, refelem=refelem, &
                continuityType="H1", interpolType="LAGRANGE")
  xi = quad%points(1, 1:2)

  CALL OK(elemsd%nns .EQ. 2 .AND. elemsd%nips .EQ. 2, "line: nns, nips")
  CALL OK(ALL(ABS(elemsd%N(1, :) - 0.5_DFP * (1.0_DFP - xi)) .LT. tol), &
          "line: N1 = (1 - xi) / 2")
  CALL OK(ALL(ABS(elemsd%N(2, :) - 0.5_DFP * (1.0_DFP + xi)) .LT. tol), &
          "line: N2 = (1 + xi) / 2")
END BLOCK

! Test 2: names in lower case, same result as LagrangeElemShapeData
BLOCK
  TYPE(ElemShapeData_) :: elemsd, ref
  TYPE(QuadraturePoint_) :: quad
  TYPE(ReferenceQuadrangle_) :: refelem

  refelem = ReferenceQuadrangle(nsd=2)
  CALL QP_Initiate(obj=quad, elemType=Quadrangle4, domainName="BIUNIT", &
                   nips=[2], quadratureType=qpopt%GaussLegendre)
  CALL Initiate(obj=elemsd, quad=quad, refelem=refelem, &
                continuityType="h1", interpolType="Lagrange")
  CALL LagrangeElemShapeData(obj=ref, quad=quad, refelem=refelem, order=1)

  CALL OK(elemsd%nns .EQ. 4 .AND. elemsd%nips .EQ. 4, &
          "quadrangle: nns, nips")
  CALL OK(ALL(ABS(elemsd%N - ref%N) .LT. tol), "quadrangle: N")
  CALL OK(ALL(ABS(elemsd%dNdXi - ref%dNdXi) .LT. tol), "quadrangle: dNdXi")
END BLOCK

END PROGRAM main

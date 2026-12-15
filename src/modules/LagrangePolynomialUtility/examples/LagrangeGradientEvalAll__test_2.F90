!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Reuse a coeff array larger than needed for values and gradients.
!
! LagrangeEvalAll_ builds coeff in a larger work array. The gradient
! routines reuse it with firstCall false. They must read the leading
! block, as LagrangeEvalAll_ wrote it.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll_
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL Check(elemType=Line, order=2_I4B, nsd=1_I4B, domainName="BIUNIT", &
           name="Line")
CALL Check(elemType=Triangle, order=2_I4B, nsd=2_I4B, domainName="UNIT", &
           name="Triangle")
CALL Check(elemType=Quadrangle, order=2_I4B, nsd=2_I4B, &
           domainName="BIUNIT", name="Quadrangle")
CALL Check(elemType=Tetrahedron, order=2_I4B, nsd=3_I4B, &
           domainName="UNIT", name="Tetrahedron")
CALL Check(elemType=Hexahedron, order=1_I4B, nsd=3_I4B, &
           domainName="BIUNIT", name="Hexahedron")

CONTAINS

SUBROUTINE Check(elemType, order, nsd, domainName, name)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: order
  !! polynomial order
  INTEGER(I4B), INTENT(IN) :: nsd
  !! number of coordinates
  CHARACTER(*), INTENT(IN) :: domainName
  !! reference domain
  CHARACTER(*), INTENT(IN) :: name
  !! label of the test

  REAL(DFP), ALLOCATABLE :: xij(:, :), x(:, :), vals(:, :), &
                            gref(:, :, :), g1(:, :, :), g2(:, :, :)
  REAL(DFP) :: coeff(30, 30)
  INTEGER(I4B) :: n, nrow, ncol, d1, d2, d3
  LOGICAL(LGT) :: firstCall

  xij = EquidistancePoint(order=order, elemType=elemType)
  n = SIZE(xij, 2)

  ALLOCATE (x(nsd, 2))
  x(:, 1) = 0.15_DFP
  x(:, 2) = 0.2_DFP
  x(1, 2) = 0.1_DFP

  ALLOCATE (vals(2, n), g2(2, n, nsd))

  ! reference: gradients without coeff
  gref = LagrangeGradientEvalAll(order=order, elemType=elemType, x=x, &
                                 xij=xij, domainName=domainName)

  ! build coeff in the larger work array
  coeff = 0.0_DFP
  firstCall = .TRUE.
  CALL LagrangeEvalAll_(order=order, elemType=elemType, x=x, xij=xij, &
                        ans=vals, nrow=nrow, ncol=ncol, &
                        domainName=domainName, coeff=coeff, &
                        firstCall=firstCall)

  ! reuse it in the function
  firstCall = .FALSE.
  g1 = LagrangeGradientEvalAll(order=order, elemType=elemType, x=x, &
                               xij=xij, domainName=domainName, &
                               coeff=coeff, firstCall=firstCall)
  CALL OK(ALL(ABS(g1 - gref) .LT. tol), &
          name//": LagrangeGradientEvalAll reuses a larger coeff")

  ! reuse it in the subroutine
  g2 = 0.0_DFP
  CALL LagrangeGradientEvalAll_(order=order, elemType=elemType, x=x, &
                                xij=xij, ans=g2, dim1=d1, dim2=d2, &
                                dim3=d3, domainName=domainName, &
                                coeff=coeff, firstCall=firstCall)
  CALL OK(d1 .EQ. 2 .AND. d2 .EQ. n .AND. d3 .EQ. nsd, &
          name//": LagrangeGradientEvalAll_ sizes")
  CALL OK(ALL(ABS(g2 - gref) .LT. tol), &
          name//": LagrangeGradientEvalAll_ reuses a larger coeff")
END SUBROUTINE Check

END PROGRAM main

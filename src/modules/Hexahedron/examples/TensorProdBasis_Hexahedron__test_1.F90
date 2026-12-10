!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the subroutines TensorProdBasis_Hexahedron_ and
! TensorProdBasisGradient_Hexahedron_ against the functions

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: &
  TensorProdBasisGradient_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  TensorProdBasisGradient_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: npts = 2, tdof = 12, b1 = poly%legendre
INTEGER(I4B), PARAMETER :: p = 1, q = 2, r = 1
REAL(DFP) :: xij(3, npts)

xij = RESHAPE([0.1_DFP, 0.2_DFP, -0.3_DFP, &
               -0.4_DFP, 0.5_DFP, 0.6_DFP], [3, 2])

! Test 1: the basis
BLOCK
  REAL(DFP) :: b(npts, tdof), ans(npts + 1, tdof + 1)
  INTEGER(I4B) :: nrow, ncol

  b = TensorProdBasis_Hexahedron(p=p, q=q, r=r, xij=xij, basisType1=b1, &
                                 basisType2=b1, basisType3=b1)
  CALL TensorProdBasis_Hexahedron_(p=p, q=q, r=r, xij=xij, &
                                   basisType1=b1, basisType2=b1, &
                                   basisType3=b1, ans=ans, nrow=nrow, &
                                   ncol=ncol)
  CALL OK(nrow .EQ. npts .AND. ncol .EQ. tdof, "basis: nrow and ncol")
  CALL OK(MAXVAL(ABS(ans(1:npts, 1:tdof) - b)) .LT. tol, "basis: values")
END BLOCK

! Test 2: the gradient of the basis
BLOCK
  REAL(DFP) :: g(npts, tdof, 3), ans(npts + 1, tdof + 1, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  g = TensorProdBasisGradient_Hexahedron(p=p, q=q, r=r, xij=xij, &
                                         basisType1=b1, basisType2=b1, &
                                         basisType3=b1)
  CALL TensorProdBasisGradient_Hexahedron_(p=p, q=q, r=r, xij=xij, &
                                           basisType1=b1, basisType2=b1, &
                                           basisType3=b1, ans=ans, &
                                           dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. npts .AND. dim2 .EQ. tdof .AND. dim3 .EQ. 3, &
          "gradient: dim1, dim2 and dim3")
  CALL OK(MAXVAL(ABS(ans(1:npts, 1:tdof, :) - g)) .LT. tol, &
          "gradient: values")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: PrincipalStretch for special and general deformation gradients
!
! F is Q1 D Q2, with rotations Q1 and Q2. So the principal stretches are
! the diagonal entries of D.

PROGRAM main
USE BaseType, ONLY: DeformationGradient_
USE EigenUtility, ONLY: GetSymEigenJacobi
USE GlobalData, ONLY: DFP
USE Rank2Tensor_Method, ONLY: DeformationGradient
USE Rank2Tensor_Method, ONLY: PrincipalStretch
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Q1(3, 3) = RESHAPE( &
                        [2.0_DFP, 2.0_DFP, -1.0_DFP, &
                         -1.0_DFP, 2.0_DFP, 2.0_DFP, &
                         2.0_DFP, -1.0_DFP, 2.0_DFP], [3, 3]) / 3.0_DFP
REAL(DFP), PARAMETER :: Q2(3, 3) = RESHAPE( &
                        [0.6_DFP, 0.8_DFP, 0.0_DFP, &
                         -0.8_DFP, 0.6_DFP, 0.0_DFP, &
                         0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 3])

CALL Check([3.0_DFP, 2.0_DFP, 0.5_DFP], tol, "distinct stretches")
CALL Check([2.0_DFP, 2.0_DFP, 0.5_DFP], tol, "two equal large stretches")
CALL Check([2.0_DFP, 0.5_DFP, 0.5_DFP], tol, "two equal small stretches")
CALL Check([1.0_DFP, 1.0_DFP, 1.0_DFP], tol, "rotation")
CALL Check([1.0_DFP + 1.0E-6_DFP, 1.0_DFP, 1.0_DFP - 1.0E-6_DFP], tol, &
           "small strain")

! a zero eigenvalue of F^T F has an error of about EPSILON, so its square
! root has an error of about 1.0E-8
CALL Check([2.0_DFP, 1.0_DFP, 0.0_DFP], 1.0E-7_DFP, "singular F")

! same result as the Jacobi method
BLOCK
  TYPE(DeformationGradient_) :: F
  REAL(DFP) :: mat(3, 3), val(3), vec(3, 3)

  mat = RESHAPE([1.2_DFP, 0.1_DFP, 0.0_DFP, &
                 0.3_DFP, 0.9_DFP, 0.2_DFP, &
                 0.0_DFP, -0.1_DFP, 1.1_DFP], [3, 3])
  F = DeformationGradient(mat)
  CALL GetSymEigenJacobi(mat=MATMUL(TRANSPOSE(mat), mat), &
                         eigenValues=val, eigenVectors=vec, maxIter=50)
  CALL OK(MAXVAL(ABS(PrincipalStretch(F) - SQRT(val))) .LT. tol, &
          "same as the Jacobi method")
END BLOCK

CONTAINS

! Compares the stretches of Q1 D Q2 with the diagonal of D
SUBROUTINE Check(diag, tol0, msg)
  REAL(DFP), INTENT(IN) :: diag(3)
  !! stretches in descending order
  REAL(DFP), INTENT(IN) :: tol0
  CHARACTER(*), INTENT(IN) :: msg

  TYPE(DeformationGradient_) :: F
  REAL(DFP) :: D(3, 3)

  D = 0.0_DFP
  D(1, 1) = diag(1)
  D(2, 2) = diag(2)
  D(3, 3) = diag(3)
  F = DeformationGradient(MATMUL(Q1, MATMUL(D, Q2)))
  CALL OK(MAXVAL(ABS(PrincipalStretch(F) - diag)) .LT. tol0, msg)
END SUBROUTINE Check

END PROGRAM main

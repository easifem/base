!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Trace of powers higher than 3

PROGRAM main
USE BaseType, ONLY: Rank2Tensor_
USE GlobalData, ONLY: DFP
USE Rank2Tensor_Method, ONLY: Rank2Tensor
USE Rank2Tensor_Method, ONLY: Trace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: A0(3, 3) = RESHAPE([2.0_DFP, 1.0_DFP, 0.0_DFP, &
                                            -1.0_DFP, 3.0_DFP, 1.0_DFP, &
                                            0.0_DFP, 1.0_DFP, 4.0_DFP], &
                                           [3, 3])

! Test 1: diagonal tensor diag(1, 2, 3), exact values
BLOCK
  TYPE(Rank2Tensor_) :: obj
  REAL(DFP) :: mat(3, 3)

  mat = 0.0_DFP
  mat(1, 1) = 1.0_DFP
  mat(2, 2) = 2.0_DFP
  mat(3, 3) = 3.0_DFP
  obj = Rank2Tensor(mat, .TRUE.)
  CALL OK(ABS(Trace(obj, power=4) - 98.0_DFP) .LT. tol, &
          "diagonal: tr(A^4) = 98")
  CALL OK(ABS(Trace(obj, power=5) - 276.0_DFP) .LT. tol, &
          "diagonal: tr(A^5) = 276")
END BLOCK

! Test 2: non-symmetric tensor, compared with repeated MATMUL
BLOCK
  TYPE(Rank2Tensor_) :: obj
  REAL(DFP) :: P(3, 3), expected

  obj = Rank2Tensor(A0)
  P = MATMUL(MATMUL(A0, A0), MATMUL(A0, A0))
  expected = P(1, 1) + P(2, 2) + P(3, 3)
  CALL OK(ABS(Trace(obj, power=4) - expected) .LT. tol * expected, &
          "general: tr(A^4)")
END BLOCK

! Test 3: a negative power uses the inverse, tr(A^-1) = 26/26
BLOCK
  TYPE(Rank2Tensor_) :: obj

  obj = Rank2Tensor(A0)
  CALL OK(ABS(Trace(obj, power=-1) - 1.0_DFP) .LT. tol, &
          "negative power: tr(A^-1) = 1")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Trace of zero and negative powers of a tensor

PROGRAM main
USE BaseType, ONLY: Rank2Tensor_
USE GlobalData, ONLY: DFP
USE Rank2Tensor_Method, ONLY: Rank2Tensor
USE Rank2Tensor_Method, ONLY: Trace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: diagonal tensor diag(1, 2, 3), exact values
BLOCK
  TYPE(Rank2Tensor_) :: obj
  REAL(DFP) :: mat(3, 3)

  mat = 0.0_DFP
  mat(1, 1) = 1.0_DFP
  mat(2, 2) = 2.0_DFP
  mat(3, 3) = 3.0_DFP
  obj = Rank2Tensor(mat, .TRUE.)
  CALL OK(ABS(Trace(obj, power=0) - 3.0_DFP) .LT. tol, &
          "diagonal: tr(A^0) = 3")
  CALL OK(ABS(Trace(obj, power=-1) - 11.0_DFP / 6.0_DFP) .LT. tol, &
          "diagonal: tr(A^-1) = 11/6")
  CALL OK(ABS(Trace(obj, power=-2) - 49.0_DFP / 36.0_DFP) .LT. tol, &
          "diagonal: tr(A^-2) = 49/36")
  CALL OK(ABS(Trace(obj, power=-3) - 251.0_DFP / 216.0_DFP) .LT. tol, &
          "diagonal: tr(A^-3) = 251/216")
END BLOCK

! Test 2: non-symmetric tensor with det = 26 and tr = 9.
! tr(A^-2) = tr(A^-1)^2 - 2 tr(A) / det(A)
BLOCK
  TYPE(Rank2Tensor_) :: obj

  obj = Rank2Tensor(RESHAPE([2.0_DFP, 1.0_DFP, 0.0_DFP, &
                             -1.0_DFP, 3.0_DFP, 1.0_DFP, &
                             0.0_DFP, 1.0_DFP, 4.0_DFP], [3, 3]))
  CALL OK(ABS(Trace(obj, power=-1) - 1.0_DFP) .LT. tol, &
          "general: tr(A^-1) = 1")
  CALL OK(ABS(Trace(obj, power=-2) - 4.0_DFP / 13.0_DFP) .LT. tol, &
          "general: tr(A^-2) = 4/13")
END BLOCK

! Test 3: a singular tensor gives zero
BLOCK
  TYPE(Rank2Tensor_) :: obj
  REAL(DFP) :: mat(3, 3)

  mat = 0.0_DFP
  mat(1, 1) = 1.0_DFP
  obj = Rank2Tensor(mat, .TRUE.)
  CALL OK(ABS(Trace(obj, power=-1)) .LT. tol, "singular: result is 0")
END BLOCK

END PROGRAM main

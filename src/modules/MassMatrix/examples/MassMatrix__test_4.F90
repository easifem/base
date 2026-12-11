!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MassMatrix_ with ansCoeff and scale
!
! The routine computes ans = ansCoeff * ans + scale * m. The old values
! of ans must be scaled once, not once per integration point.
! The test has 2 test functions, 1 trial function and 3 points. All
! shape functions and weights are simple numbers, so m is [6; 14].

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: N(2, 3), M(1, 3), one(3), mexact(2, 1)

N(1, :) = 1.0_DFP
N(2, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
M(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
one = 1.0_DFP
mexact = RESHAPE([6.0_DFP, 14.0_DFP], [2, 1])

! Test 1: ansCoeff = 0.5 scales the old values once
BLOCK
  REAL(DFP) :: ans(3, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = 8.0_DFP
  CALL MassMatrix_(N=N, M=M, js=one, ws=one, thickness=one, nips=3, &
                   nns1=2, nns2=1, ans=ans, nrow=nrow, ncol=ncol, &
                   ansCoeff=0.5_DFP, scale=2.0_DFP)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "ansCoeff=0.5: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 1:1) - (4.0_DFP + 2.0_DFP * mexact)) &
              .LT. tol), "ansCoeff=0.5: 0.5 ans + 2 m")
  CALL OK(ALL(ABS(ans(:, 2) - 8.0_DFP) .LT. tol) .AND. &
          ABS(ans(3, 1) - 8.0_DFP) .LT. tol, &
          "ansCoeff=0.5: rest of ans is unchanged")
END BLOCK

! Test 2: ansCoeff = 0 drops the old values and keeps every point
BLOCK
  REAL(DFP) :: ans(2, 1)
  INTEGER(I4B) :: nrow, ncol

  ans = 8.0_DFP
  CALL MassMatrix_(N=N, M=M, js=one, ws=one, thickness=one, nips=3, &
                   nns1=2, nns2=1, ans=ans, nrow=nrow, ncol=ncol, &
                   ansCoeff=0.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(ABS(ans - mexact) .LT. tol), "ansCoeff=0: m")
END BLOCK

END PROGRAM main

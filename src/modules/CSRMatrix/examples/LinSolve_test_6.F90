!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: LinSolve with SuperLU, flags of L and U after a failed dgssvx
!
! Description:
!   Regression test of issue 1000. Before the fix, SuperluDGSSVX marked
!   L and U as initiated after every call of dgssvx, also when dgssvx
!   stopped at an illegal argument and created no factors. Deallocate
!   then freed L and U that did not exist. Now the flags are set only
!   when dgssvx created L and U. The test passes the illegal value
!   equil = 99, so dgssvx returns info < 0. It checks the flags, then
!   solves again with valid options. A singular matrix gives
!   0 < info <= n, and then L and U exist.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: A(7) = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, &
                                3.0_DFP, 1.0_DFP, 6.0_DFP]
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 5, 8]
INTEGER(I4B), PARAMETER :: JA(7) = [1, 3, 1, 2, 1, 2, 3]
REAL(DFP), PARAMETER :: Ad(3, 3) = RESHAPE([ &
                        4.0_DFP, 2.0_DFP, 3.0_DFP, &
                        0.0_DFP, 5.0_DFP, 1.0_DFP, &
                        1.0_DFP, 0.0_DFP, 6.0_DFP], [3, 3])
!! dense copy of the CSR matrix, given column by column

! Test 1: illegal argument on the first call, then a valid solve
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(3), b(3)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 0.0_DFP

  CALL LinSolve(x=x, a=mat, b=b, equil=99_I4B, info=info)
  CALL OK(info .LT. 0, "illegal equil: info < 0")
  CALL OK(.NOT. mat%slu%isLInitiated, "illegal equil: L is not initiated")
  CALL OK(.NOT. mat%slu%isUInitiated, "illegal equil: U is not initiated")

  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "valid solve after the failure: info")
  CALL OK(mat%slu%isLInitiated .AND. mat%slu%isUInitiated, &
          "valid solve after the failure: L and U are initiated")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "valid solve after the failure: A x = b")

  CALL DEALLOCATE(mat)
  CALL OK(.NOT. ASSOCIATED(mat%slu), "illegal equil: Deallocate")
END BLOCK

! Test 2: singular matrix, L and U exist
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: x(2), b(2)
  INTEGER(I4B) :: info

  CALL Initiate(obj=mat, A=[1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP], &
                IA=[1, 3, 5], JA=[1, 2, 1, 2])
  b = [1.0_DFP, 2.0_DFP]
  x = 0.0_DFP

  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .GT. 0 .AND. info .LE. 2, "singular matrix: 0 < info <= n")
  CALL OK(mat%slu%isLInitiated .AND. mat%slu%isUInitiated, &
          "singular matrix: L and U are initiated")

  CALL DEALLOCATE(mat)
  CALL OK(.NOT. ASSOCIATED(mat%slu), "singular matrix: Deallocate")
END BLOCK

END PROGRAM main

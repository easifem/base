!> author: Shion Shimizu
! date: 2026-12-02
! summary: SuperluDeallocate frees the SuperLU data of a matrix
!
! Description:
!   A matrix is solved with LinSolve, which sets up `mat%slu`. Then
!   SuperluDeallocate frees it. A second call does nothing. A new
!   LinSolve sets up the SuperLU data again and solves correctly.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: SuperluDeallocate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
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
REAL(DFP) :: x(3), b(3)
INTEGER(I4B) :: info

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
b = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! Test 1: LinSolve sets up the SuperLU data
CALL LinSolve(x=x, a=mat, b=b, info=info)
CALL OK(ASSOCIATED(mat%slu), "LinSolve: slu is associated")

! Test 2: SuperluDeallocate frees the SuperLU data
CALL SuperluDeallocate(obj=mat)
CALL OK(.NOT. ASSOCIATED(mat%slu), "SuperluDeallocate: slu is freed")

! Test 3: the CSR matrix itself is kept
CALL OK(ALLOCATED(mat%A), "SuperluDeallocate: values are kept")

! Test 4: a second call does nothing
CALL SuperluDeallocate(obj=mat)
CALL OK(.NOT. ASSOCIATED(mat%slu), "SuperluDeallocate: second call")

! Test 5: LinSolve sets up the SuperLU data again
x = 0.0_DFP
CALL LinSolve(x=x, a=mat, b=b, info=info)
CALL OK(info .EQ. 0, "LinSolve after SuperluDeallocate: info")
CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
        "LinSolve after SuperluDeallocate: A x = b")

CALL DEALLOCATE(mat)

END PROGRAM main

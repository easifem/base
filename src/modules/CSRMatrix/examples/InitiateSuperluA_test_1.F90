!> author: Shion Shimizu
! date: 2026-12-02
! summary: InitiateSuperluA copies a CSR matrix to SuperLU
!
! Description:
!   A small CSR matrix is copied to the SuperLU data `mat%slu`. The
!   values, the zero-based row pointers and the zero-based column
!   indices are checked. `mat%slu` must be allocated before the call;
!   LinSolve does this on its first call.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: InitiateSuperluA
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
REAL(DFP), PARAMETER :: A(7) = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, &
                                3.0_DFP, 1.0_DFP, 6.0_DFP]
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 5, 8]
INTEGER(I4B), PARAMETER :: JA(7) = [1, 3, 1, 2, 1, 2, 3]

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
ALLOCATE (mat%slu)

CALL InitiateSuperluA(obj=mat)

! Test 1: SuperLU matrix A is marked as initiated
CALL OK(mat%slu%isAInitiated, "InitiateSuperluA: isAInitiated")

! Test 2: values are copied
CALL OK(MAXVAL(ABS(mat%slu%nzval - A)) .LT. tol, &
        "InitiateSuperluA: nzval")

! Test 3: row pointers are zero-based
CALL OK(ALL(mat%slu%ia .EQ. IA - 1), "InitiateSuperluA: ia")

! Test 4: column indices are zero-based
CALL OK(ALL(mat%slu%ja .EQ. JA - 1), "InitiateSuperluA: ja")

CALL DEALLOCATE(mat)

! Test 5: Deallocate frees the SuperLU data
CALL OK(.NOT. ASSOCIATED(mat%slu), "Deallocate: slu is freed")

END PROGRAM main

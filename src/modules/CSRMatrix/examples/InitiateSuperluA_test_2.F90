!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: InitiateSuperluA allocates mat%slu on a fresh matrix
!
! Description:
!   InitiateSuperluA is called on a fresh matrix, whose `mat%slu` is
!   null. The routine must allocate `mat%slu` and copy the matrix.
!   Before the fix it read the null pointer and crashed
!   (easifem/base#704).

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

! Test 1: slu is null on a fresh matrix
CALL OK(.NOT. ASSOCIATED(mat%slu), "fresh matrix: slu is null")

CALL InitiateSuperluA(obj=mat)

! Test 2: InitiateSuperluA allocates slu
CALL OK(ASSOCIATED(mat%slu), "InitiateSuperluA: slu is allocated")

! Test 3: SuperLU matrix A is marked as initiated
CALL OK(mat%slu%isAInitiated, "InitiateSuperluA: isAInitiated")

! Test 4: values are copied
CALL OK(MAXVAL(ABS(mat%slu%nzval - A)) .LT. tol, &
        "InitiateSuperluA: nzval")

CALL DEALLOCATE(mat)

END PROGRAM main

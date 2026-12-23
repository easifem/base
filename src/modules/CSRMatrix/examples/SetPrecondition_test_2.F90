!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: SetPrecondition returns an error code, and can be used again
!
! Description:
!   Wrong input must give the documented value of ierr and an empty
!   preconditioner, and the program must continue. The same precond is then
!   used for a correct matrix. A copy must stay correct after the original
!   is deallocated.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE CSRMatrix_Method, ONLY: ApplyPrecondition
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat, zeroRow, noDiag, zeroPivot, rect
TYPE(CSRPrecondition_) :: precond, precond2
INTEGER(I4B) :: ierr
REAL(DFP) :: sol(3), sol2(3)
REAL(DFP), PARAMETER :: rhs(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! tridiag(-1, 4, -1)
CALL Initiate(obj=mat, IA=[1, 3, 6, 8], JA=[1, 2, 1, 2, 3, 2, 3], &
              A=[4.0_DFP, -1.0_DFP, -1.0_DFP, 4.0_DFP, -1.0_DFP, &
                 -1.0_DFP, 4.0_DFP])
! row 2 is zero
CALL Initiate(obj=zeroRow, IA=[1, 2, 3, 4], JA=[1, 2, 3], &
              A=[1.0_DFP, 0.0_DFP, 1.0_DFP])
! row 2 has no diagonal entry
CALL Initiate(obj=noDiag, IA=[1, 2, 4, 5], JA=[1, 1, 3, 3], &
              A=[1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP])
! the second pivot is zero: rows (1, 1, 0), (1, 1, 1), (0, 0, 1)
CALL Initiate(obj=zeroPivot, IA=[1, 3, 6, 7], JA=[1, 2, 1, 2, 3, 3], &
              A=[1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP])
! 2 rows and 3 columns
CALL Initiate(obj=rect, ncol=3, nrow=2)

! Test 1: ILU0 and MILU0
CALL SetPrecondition(noDiag, precond, TypePrecondOpt%ilu0, ierr=ierr)
CALL Check(2, "ilu0, no diagonal in row 2")
CALL SetPrecondition(noDiag, precond, TypePrecondOpt%milu0, ierr=ierr)
CALL Check(2, "milu0, no diagonal in row 2")
CALL SetPrecondition(zeroPivot, precond, TypePrecondOpt%ilu0, ierr=ierr)
CALL Check(2, "ilu0, zero pivot in row 2")

! Test 2: zero row and zero pivot
CALL SetPrecondition(zeroRow, precond, TypePrecondOpt%ilut, ierr=ierr)
CALL Check(-5, "ilut, zero row")
CALL SetPrecondition(zeroRow, precond, TypePrecondOpt%ilutp, ierr=ierr)
CALL Check(-5, "ilutp, zero row")
CALL SetPrecondition(zeroRow, precond, TypePrecondOpt%ilud, ierr=ierr)
CALL Check(-5, "ilud, zero row")
CALL SetPrecondition(zeroRow, precond, TypePrecondOpt%iludp, ierr=ierr)
CALL Check(-5, "iludp, zero row")
CALL SetPrecondition(zeroPivot, precond, TypePrecondOpt%iluk, ierr=ierr)
CALL Check(-5, "iluk, zero pivot")

! Test 3: wrong options
CALL SetPrecondition(mat, precond, TypePrecondOpt%ilut, lfil=-1, ierr=ierr)
CALL Check(-4, "ilut, negative lfil")
CALL SetPrecondition(mat, precond, TypePrecondOpt%iluk, lfil=-1, ierr=ierr)
CALL Check(-4, "iluk, negative lfil")
CALL SetPrecondition(mat, precond, TypePrecondOpt%ilutp, mbloc=0, ierr=ierr)
CALL Check(-4, "ilutp, mbloc is 0")
CALL SetPrecondition(mat, precond, TypePrecondOpt%iludp, mbloc=0, ierr=ierr)
CALL Check(-4, "iludp, mbloc is 0")
CALL SetPrecondition(rect, precond, TypePrecondOpt%ilut, ierr=ierr)
CALL Check(-6, "matrix is not square")
CALL SetPrecondition(mat, precond, TypePrecondOpt%none, ierr=ierr)
CALL Check(-7, "name is none")
CALL SetPrecondition(mat, precond, TypePrecondOpt%saamg, ierr=ierr)
CALL Check(-7, "name is saamg")

! Test 4: use the same precond again, first with and then without IPERM
CALL SetPrecondition(mat, precond, TypePrecondOpt%ilutp, lfil=3, &
                     droptol=0.0_DFP, ierr=ierr)
CALL OK(ierr .EQ. 0 .AND. ALLOCATED(precond%IPERM), "ilutp after errors")
CALL SetPrecondition(mat, precond, TypePrecondOpt%ilu0, ierr=ierr)
CALL OK(ierr .EQ. 0 .AND. .NOT. ALLOCATED(precond%IPERM), &
        "ilu0 after ilutp: no old IPERM")

! Test 5: a copy is independent
precond2 = precond
CALL ApplyPrecondition(precond, sol, rhs)
CALL DEALLOCATE(precond)
CALL OK(IsEmpty(precond), "DEALLOCATE")
CALL ApplyPrecondition(precond2, sol2, rhs)
CALL OK(ALL(sol .EQ. sol2), "a copy gives the same solution")

! Test 6: ierr is absent
CALL SetPrecondition(mat, precond, TypePrecondOpt%ilut)
CALL OK(precond%isInitiated .AND. precond%lfil .EQ. 5 .AND. &
        precond%droptol .EQ. 0.005_DFP, "default options without ierr")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(precond2)
CALL DEALLOCATE(mat)
CALL DEALLOCATE(zeroRow)
CALL DEALLOCATE(noDiag)
CALL DEALLOCATE(zeroPivot)
CALL DEALLOCATE(rect)

CONTAINS

SUBROUTINE Check(expected, msg)
  INTEGER(I4B), INTENT(IN) :: expected
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(ierr .EQ. expected, msg//": ierr")
  CALL OK(IsEmpty(precond), msg//": precond is empty")
END SUBROUTINE Check

FUNCTION IsEmpty(obj) RESULT(ans)
  TYPE(CSRPrecondition_), INTENT(IN) :: obj
  LOGICAL(LGT) :: ans

  ans = .NOT. obj%isInitiated .AND. obj%nrow .EQ. 0 .AND. &
        obj%nnz .EQ. 0 .AND. obj%pmatName .EQ. TypePrecondOpt%none .AND. &
        .NOT. ALLOCATED(obj%A) .AND. .NOT. ALLOCATED(obj%JA) .AND. &
        .NOT. ALLOCATED(obj%JU) .AND. .NOT. ALLOCATED(obj%IPERM) .AND. &
        .NOT. ALLOCATED(obj%LEVS)
END FUNCTION IsEmpty

END PROGRAM main

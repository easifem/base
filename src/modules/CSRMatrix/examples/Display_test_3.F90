!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Display a SparseMatrixReOrdering_
!
! Description:
!   Regression test for easifem/base#986. Before the fix, Display of a
!   SparseMatrixReOrdering_ was not public, so this program did not
!   compile.
!
!   The ordering is set by hand, so the test does not need Metis.
!   Display writes PERM and IPERM to the given unit. The name of the
!   ordering goes to the standard output.

PROGRAM main
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_3.txt"
TYPE(SparseMatrixReOrdering_) :: reorder

reorder%name = "manual"
reorder%PERM = [2, 3, 1]
reorder%IPERM = [3, 1, 2]

! Test 1: PERM and IPERM are written to the unit
BLOCK
  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isPerm, isIperm

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL Display(reorder, "reorder", unitNo=unitNo)

  REWIND (unitNo)
  isPerm = .FALSE.
  isIperm = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, "IPERM=") .GT. 0) isIperm = .TRUE.
    IF (INDEX(aline, " PERM=") .GT. 0 .OR. aline(1:5) .EQ. "PERM=") THEN
      isPerm = .TRUE.
    END IF
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(isPerm, "PERM is written")
  CALL OK(isIperm, "IPERM is written")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Display a SparseMatrixReOrdering_, msg and name go to unitNo
!
! Description:
!   Regression test for easifem/base#987. Display must write msg, the
!   name of the ordering, PERM and IPERM to unitNo. The old code
!   ignored msg and wrote the name to the standard output.
!
!   The ordering is set by hand, so the test does not need Metis.

PROGRAM main
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_4.txt"
TYPE(SparseMatrixReOrdering_) :: reorder

reorder%name = "myName"
reorder%PERM = [2, 3, 1]
reorder%IPERM = [3, 1, 2]

! Test 1: msg, name, PERM and IPERM are written to the unit
BLOCK
  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isMsg, isName, isIperm

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL Display(reorder, "my reorder", unitNo=unitNo)

  REWIND (unitNo)
  isMsg = .FALSE.
  isName = .FALSE.
  isIperm = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, "my reorder") .GT. 0) isMsg = .TRUE.
    IF (INDEX(aline, "myName") .GT. 0) isName = .TRUE.
    IF (INDEX(aline, "IPERM=") .GT. 0) isIperm = .TRUE.
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(isMsg, "msg is written to unitNo")
  CALL OK(isName, "name is written to unitNo")
  CALL OK(isIperm, "IPERM is written to unitNo")
END BLOCK

END PROGRAM main

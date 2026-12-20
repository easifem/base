!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Display a CSR matrix without values, and an empty matrix
!
! Description:
!   Regression test for easifem/base#977. Display must not pass
!   unallocated arrays to the Sparsekit routine DUMP.
!
!   Test 1 displays a matrix whose values are not allocated. Only the
!   pattern is written, one "columns = " line for each row.
!   Test 2 displays a matrix that was never initiated, so its pattern
!   is not allocated either. Only the header is written.
!   Run a Debug build with -fcheck=all to see the old error.
!
!   The pattern of test 1 is
!
!   | x 0 x |
!   | 0 x 0 |
!   | x 0 x |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Display
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_2.txt"

! Test 1: values not allocated, the pattern is written
BLOCK
  TYPE(CSRMatrix_) :: mat
  INTEGER(I4B) :: unitNo, iostat, nCol
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isMsg

  CALL Initiate(obj=mat, &
                A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
                IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3])
  DEALLOCATE (mat%A)

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL Display(mat, "pattern only", unitNo=unitNo)

  REWIND (unitNo)
  nCol = 0
  isMsg = .FALSE.
  readLoop1: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop1
    IF (INDEX(aline, "pattern only") .GT. 0) isMsg = .TRUE.
    IF (INDEX(aline, "columns = ") .GT. 0) nCol = nCol + 1
  END DO readLoop1
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(isMsg, "no values: message is written")
  CALL OK(nCol .EQ. 3, "no values: one pattern line per row")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: empty matrix, no pattern, only the header is written
BLOCK
  TYPE(CSRMatrix_) :: mat
  INTEGER(I4B) :: unitNo, iostat, nCol
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isMsg

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL Display(mat, "empty matrix", unitNo=unitNo)

  REWIND (unitNo)
  nCol = 0
  isMsg = .FALSE.
  readLoop2: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop2
    IF (INDEX(aline, "empty matrix") .GT. 0) isMsg = .TRUE.
    IF (INDEX(aline, "columns = ") .GT. 0) nCol = nCol + 1
  END DO readLoop2
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(isMsg, "empty: message is written")
  CALL OK(nCol .EQ. 0, "empty: no pattern lines")
END BLOCK

END PROGRAM main

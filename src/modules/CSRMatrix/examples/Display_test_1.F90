!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Display the content of a CSR matrix
!
! Description:
!   A small CSR matrix is displayed on the screen, and then written
!   to a file through unitNo. The test reads the file back and checks
!   that the message and the matrix data are in it.
!
!   The matrix is
!
!   | 1 0 2 |
!   | 0 3 0 |
!   | 4 0 5 |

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

CHARACTER(*), PARAMETER :: fname = "Display_test_1.txt"
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
              IA=[1, 3, 4, 6], JA=[1, 3, 2, 1, 3])

! Test 1: display on the screen (stdout)
CALL Display(mat, "mat = ")

! Test 2: write to a file, the message and the data are in it
BLOCK
  INTEGER(I4B) :: unitNo, iostat, nlines
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isMsg, isOwner

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL Display(mat, "Display_test_1 matrix", unitNo=unitNo)

  REWIND (unitNo)
  nlines = 0
  isMsg = .FALSE.
  isOwner = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    nlines = nlines + 1
    IF (INDEX(aline, "Display_test_1 matrix") .GT. 0) isMsg = .TRUE.
    IF (INDEX(aline, "CSR OWNERSHIP") .GT. 0) isOwner = .TRUE.
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(nlines .GT. 0, "unitNo: output is written to the file")
  CALL OK(isMsg, "unitNo: message is written")
  CALL OK(isOwner, "unitNo: ownership is written")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

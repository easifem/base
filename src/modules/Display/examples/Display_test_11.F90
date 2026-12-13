!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Shortened long matrices, logical arrays and string vectors

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_11.txt"
INTEGER(I4B) :: u, n, ii
INTEGER(I4B) :: tall(10, 3), wide(3, 10)
LOGICAL(LGT) :: mask3(2, 2, 2), mask4(2, 2, 2, 2)
LOGICAL :: tallDots, tallCut, wideDots, wideCut, has3, has4
CHARACTER(80) :: lines(40)

tall = RESHAPE([(ii, ii=1, 30)], [10, 3])
wide = RESHAPE([(ii, ii=1, 30)], [3, 10])
mask3 = .TRUE.
mask4 = .FALSE.

! Send stdout to a file, so that the shortened form can be read back
! Row 5 of tall holds 5, 15 and 25; column 5 of wide holds 13, 14, 15
OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
CALL Display(val=tall, msg="tall")
CLOSE (stdout)
OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
CALL ReadLines(u, lines, n)
tallDots = .FALSE.
DO ii = 1, MIN(n, 40)
  IF (LEN_TRIM(lines(ii)) .GT. 0) THEN
    IF (VERIFY(lines(ii), " :") .EQ. 0) tallDots = .TRUE.
  END IF
END DO
tallCut = .NOT. ANY(INDEX(lines(1:MIN(n, 40)), "15") .GT. 0)

OPEN (UNIT=stdout, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
CALL Display(val=wide, msg="wide")
CLOSE (stdout)
OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
CALL ReadLines(u, lines, n)
wideDots = ANY(INDEX(lines(1:MIN(n, 40)), "...") .GT. 0)
wideCut = .NOT. ANY(INDEX(lines(1:MIN(n, 40)), "13") .GT. 0)

OPEN (NEWUNIT=u, FILE=fname, STATUS="OLD", ACTION="READ")
CLOSE (u, STATUS="DELETE")
OPEN (UNIT=stdout, FILE="/dev/stdout", ACTION="WRITE")

! Test 1: a matrix with 10 rows and 3 columns is shortened on stdout
CALL OK(tallCut, "tall matrix: middle rows are hidden")
CALL OK(tallDots, "tall matrix: dots between the first and last rows")

! Test 2: a matrix with 3 rows and 10 columns is shortened on stdout
CALL OK(wideCut, "wide matrix: middle columns are hidden")
CALL OK(wideDots, "wide matrix: dots between the columns")

! Test 3: a logical rank 3 array, slice by slice
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=mask3, msg="mask3", unitNo=u)
CALL ReadLines(u, lines, n)
has3 = ANY(INDEX(lines(1:MIN(n, 40)), "mask3( :, :, 2 )") .EQ. 1)
CALL OK(has3, "logical rank 3: second slice")

! Test 4: a logical rank 4 array, slice by slice
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=mask4, msg="mask4", unitNo=u)
CALL ReadLines(u, lines, n)
has4 = ANY(INDEX(lines(1:MIN(n, 40)), "mask4( :, :, 2, 2 )") .EQ. 1)
CALL OK(has4, "logical rank 4: last slice")

! Test 5: a vector of strings, as a column
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=["ab", "cd"], msg="s", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 4, "string vector: four lines")
CALL OK(lines(3) .EQ. "ab", "string vector: first entry")
CALL OK(lines(4) .EQ. "cd", "string vector: second entry")

CONTAINS

! Reads all lines of iunit and closes it
SUBROUTINE ReadLines(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER :: ios

  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadLines

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Print information on a VBR matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: VBRDisplayInfo
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The test writes the report to a scratch file, and reads it again
INTEGER(I4B) :: iwk(9), u

OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: a dense 3 x 3 matrix. The blocks have the sizes 1 and 2.
!   | x | x x |
!   |---|-----|
!   | x | x x |
!   | x | x x |
CALL VBRDisplayInfo(2, 2, [1, 2, 4], [1, 2, 4], [1, 3, 5], [1, 2, 4, 6, &
  10], iwk, u)
CALL OK(GetValue("Number of rows") .EQ. 3, "rows")
CALL OK(GetValue("Number of nonzero elements") .EQ. 9, "elements")
CALL OK(GetValue("Number of block rows") .EQ. 2, "block rows")
CALL OK(GetValue("Number of nonzero blocks") .EQ. 4, "blocks")
CALL OK(GetValue("Number of different blocksizes") .EQ. 2, "block sizes")

! Test 2: a 3 x 2 matrix with the block rows 1 and 2 to 3
REWIND (u)
CALL VBRDisplayInfo(2, 2, [1, 2, 4], [1, 2, 3], [1, 3, 5], [1, 2, 3, 5, 7], &
  iwk, u)
CALL OK(GetValue("Non-square matrix") .EQ. 0, "message for other matrices")
CALL OK(GetValue("Number of nonzero elements") .EQ. 6, &
        "3 x 2 matrix: elements")

CLOSE (u)

CONTAINS

! Find the line with this text, and read the number after the equal sign.
! The result is 0 if the line has no number, and -1 if there is no line.
INTEGER(I4B) FUNCTION GetValue(text)
  CHARACTER(*), INTENT(IN) :: text
  CHARACTER(100) :: line
  INTEGER(I4B) :: ios, k
  GetValue = -1
  REWIND (u)
  DO
    READ (u, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, text) .EQ. 0) CYCLE
    GetValue = 0
    k = INDEX(line, "=")
    IF (k .GT. 0) READ (line(k + 1:), *) GetValue
    EXIT
  END DO
END FUNCTION GetValue

END PROGRAM main

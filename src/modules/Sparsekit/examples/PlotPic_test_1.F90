!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Plot the pattern of a matrix in pic

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PlotPic
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The matrix is
!   | 4 1 0 |
!   | 2 5 3 |
!   | 0 0 6 |
! The file has one line with a point for each element
INTEGER(I4B) :: u
CHARACTER(72) :: title
CHARACTER(8) :: key

title = "Small matrix"
key = "SMALL"
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: CSR format, 7 inches, without a caption
CALL PlotPic(3, 3, 0, [1, 2, 1, 2, 3, 3], [1, 3, 6, 7], title, key, "RUA", &
  0, u)
CALL OK(CountLines(" at ") - CountLines("box") .EQ. 6, &
        "one point for each element")
CALL OK(CountLines(".PS 5in") .EQ. 0, "size of 7 inches")
CALL OK(CountLines(".PE") .EQ. 1, "end of the plot")
CALL OK(CountLines("Dimension") .EQ. 0, "no caption")

! Test 2: CSC format, 5 inches, with a caption
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL PlotPic(3, 3, 1, [1, 2, 1, 2, 2, 3], [1, 3, 5, 7], title, key, "RUA", &
  11, u)
CALL OK(CountLines(" at ") - CountLines("box") .EQ. 6, "CSC: points")
CALL OK(CountLines(".PS 5in") .EQ. 1, "size of 5 inches")
CALL OK(CountLines("Small matrix") .EQ. 1, "caption: title")
CALL OK(CountLines("Dimension: 3 x 3") .EQ. 1, "caption: size")

CLOSE (u)

CONTAINS

! Count the lines of the file that contain this text
INTEGER(I4B) FUNCTION CountLines(text)
  CHARACTER(*), INTENT(IN) :: text
  CHARACTER(120) :: line
  INTEGER(I4B) :: ios
  CountLines = 0
  REWIND (u)
  DO
    READ (u, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, text) .GT. 0) CountLines = CountLines + 1
  END DO
END FUNCTION CountLines

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Plot the pattern of a matrix in PostScript

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PlotPostScript
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The matrix is
!   | 4 1 0 |
!   | 2 5 3 |
!   | 0 0 6 |
! The file has one line with the letter p for each element
INTEGER(I4B) :: u

OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: CSR format, a title, and one separation line after row 1
CALL PlotPostScript(3, 3, 0, [1, 2, 1, 2, 3, 3], [1, 3, 6, 7], "Plot (A)", &
  0, 10.0, "cm", 1, [1], u)
CALL OK(CountLines("%!") .EQ. 1, "first line")
CALL OK(CountLines("showpage") .EQ. 1, "last line")
CALL OK(CountLines(CHAR(92)//"(A"//CHAR(92)//")) Cshow") .EQ. 1, &
        "title with parentheses")
CALL OK(CountLines("  p") .EQ. 6, "one mark for each element")
CALL OK(CountLines("     2      1  p") .EQ. 1, &
        "position of the element (2, 3)")
CALL OK(CountLines(" lineto stroke") .EQ. 2, "separation lines")

! Test 2: CSC format, without a title
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL PlotPostScript(3, 3, 1, [1, 2, 1, 2, 2, 3], [1, 3, 5, 7], " ", 0, &
  10.0, "cm", 0, [0], u)
CALL OK(CountLines("  p") .EQ. 6, "CSC: one mark for each element")
CALL OK(CountLines("     2      1  p") .EQ. 1, &
        "CSC: position of the element (2, 3)")
CALL OK(CountLines("Helvetica") .EQ. 0, "CSC: no title")

! Test 3: MSR format. The plot also contains the diagonal.
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL PlotPostScript(3, 3, 2, [5, 6, 8, 8, 2, 1, 3], [5, 6, 8, 8, 2, 1, 3], &
  " ", 0, 10.0, "cm", 0, [0], u)
CALL OK(CountLines("  p") .EQ. 6, "MSR: one mark for each element")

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

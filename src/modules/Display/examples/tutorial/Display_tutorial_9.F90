!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Long vectors and matrices are shortened on the screen only
!
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
IMPLICIT NONE

INTEGER(I4B) :: u, ii
INTEGER(I4B) :: vec(20), mat(10, 10)

vec = [(ii, ii=1, 20)]
mat = RESHAPE([(ii, ii=1, 100)], [10, 10])

PRINT "(/,A)", "## A long vector on the screen"
CALL Display(val=vec, msg="vec", unitNo=stdout, orient="row")

PRINT "(/,A)", "## A large matrix on the screen"
CALL Display(val=mat, msg="mat", unitNo=stdout)

PRINT "(/,A)", "## A file gets every entry of the vector"
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=vec, msg="vec", unitNo=u, orient="row")
CALL Echo(u)

PRINT "(/,A)", "## A file gets every entry of the matrix"
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=mat, msg="mat", unitNo=u)
CALL Echo(u)

CONTAINS

! Writes the lines of the file iunit on the screen and closes the file
SUBROUTINE Echo(iunit)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(120) :: line, msg
  INTEGER(I4B) :: ios

  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    PRINT "(A)", TRIM(line)
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE Echo

END PROGRAM main

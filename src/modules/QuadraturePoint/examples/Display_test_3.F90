!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Display and MdEncode of a reused object
!
! Description:
!   `reused` first holds a larger rule, so `obj%points` is larger than the
!   data. Its output must be the same as the output of a new object.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Display
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_3.txt"
INTEGER(I4B), PARAMETER :: maxLine = 40
TYPE(QuadraturePoint_) :: new, reused
TYPE(String) :: md1, md2
REAL(DFP) :: pts(3, 2)
CHARACTER(200) :: lines1(maxLine), lines2(maxLine)
INTEGER(I4B) :: n1, n2

pts(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
pts(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]
CALL Initiate(obj=new, points=pts)

CALL Initiate(obj=reused, tXi=3_I4B, tpoints=9_I4B)
reused%points = 99.0_DFP
CALL Initiate(obj=reused, points=pts)
CALL OK(SIZE(reused%points) .GT. SIZE(pts), "the memory is larger")

! Test 1: Display
CALL WriteFile(new, lines1, n1)
CALL WriteFile(reused, lines2, n2)
CALL OK(n1 .GT. 5 .AND. n1 .EQ. n2, "Display: number of lines")
CALL OK(ALL(lines1 .EQ. lines2), "Display: same output")

! Test 2: MdEncode
md1 = MdEncode(new)
md2 = MdEncode(reused)
CALL OK(LEN_TRIM(md1%chars()) .GT. 0 .AND. &
        md1%chars() .EQ. md2%chars(), "MdEncode: same output")

! Test 3: no points, but the memory is still there
CALL Initiate(obj=reused, tXi=2_I4B, tpoints=0_I4B)
CALL WriteFile(reused, lines2, n2)
CALL OK(n2 .EQ. 1 .AND. lines2(1) .EQ. "quad: (empty)", "Display: no points")
md2 = MdEncode(reused)
CALL OK(LEN_TRIM(md2%chars()) .EQ. 0, "MdEncode: no points")

CONTAINS

!> Displays `quad` in a file and reads the file into `lines`
SUBROUTINE WriteFile(quad, lines, n)
  TYPE(QuadraturePoint_), INTENT(IN) :: quad
  !! object to display
  CHARACTER(200), INTENT(INOUT) :: lines(:)
  !! lines of the file
  INTEGER(I4B), INTENT(OUT) :: n
  !! number of lines
  INTEGER(I4B) :: iunit, ios
  CHARACTER(200) :: aline, emsg

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL Display(quad, msg="quad:", unitno=iunit)
  CLOSE (iunit)

  lines = ""
  n = 0
  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=emsg) aline
    IF (ios .NE. 0) EXIT readLoop
    n = n + 1
    IF (n .LE. SIZE(lines)) lines(n) = aline
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE WriteFile

END PROGRAM main

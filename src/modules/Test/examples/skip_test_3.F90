!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: lines that skip writes on a terminal

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Base, ONLY: GetPrettySkip
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: ESC = ACHAR(27)
CHARACTER(*), PARAMETER :: DASH = ACHAR(226)//ACHAR(128)//ACHAR(147)
CHARACTER(*), PARAMETER :: GREY = "38;5;244"

CHARACTER(:), ALLOCATABLE :: aline

! Test 1: with a reason
aline = GetPrettySkip(7_I4B, "no GPU  ")
CALL OK(GetText(aline) .EQ. " "//DASH//"    7  SKIP: no GPU", "reason")
CALL OK(INDEX(aline, GREY) .GT. 0, "the line is grey")

! Test 2: without a reason
aline = GetPrettySkip(12_I4B, "")
CALL OK(GetText(aline) .EQ. " "//DASH//"   12  SKIP", "no reason")

CONTAINS

! Returns str without the escape codes of the colors
FUNCTION GetText(str) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: str
  !! text with escape codes
  CHARACTER(:), ALLOCATABLE :: ans
  !! text without escape codes

  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isCode

  ans = ""
  isCode = .FALSE.
  DO ii = 1, LEN(str)
    IF (str(ii:ii) .EQ. ESC) THEN
      isCode = .TRUE.
    END IF

    IF (.NOT. isCode) THEN
      ans = ans//str(ii:ii)
    ELSE IF (str(ii:ii) .EQ. "m") THEN
      isCode = .FALSE.
    END IF
  END DO
END FUNCTION GetText

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: lines that testline writes on a terminal

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Base, ONLY: GetPrettyLine
USE Test_Base, ONLY: GetPrettyValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: ESC = ACHAR(27)
CHARACTER(*), PARAMETER :: CHECK = ACHAR(226)//ACHAR(156)//ACHAR(148)
CHARACTER(*), PARAMETER :: CROSS = ACHAR(226)//ACHAR(156)//ACHAR(152)
CHARACTER(*), PARAMETER :: RING = ACHAR(226)//ACHAR(151)//ACHAR(139)
CHARACTER(*), PARAMETER :: GREEN = "38;5;114", RED = "38;5;204"
CHARACTER(*), PARAMETER :: YELLOW = "38;5;179"

LOGICAL(LGT), PARAMETER :: yes = .TRUE., no = .FALSE.
CHARACTER(:), ALLOCATABLE :: aline

! Test 1: symbol, number and name
aline = GetPrettyLine(yes, 1_I4B, "good", no, "")
CALL OK(GetText(aline) .EQ. " "//CHECK//"    1  good", "passed test")
CALL OK(INDEX(aline, GREEN) .GT. 0, "passed test is green")

aline = GetPrettyLine(no, 12_I4B, "bad", no, "")
CALL OK(GetText(aline) .EQ. " "//CROSS//"   12  bad", "failed test")
CALL OK(INDEX(aline, RED) .GT. 0, "failed test is red")

aline = GetPrettyLine(yes, 12345_I4B, "", no, "")
CALL OK(GetText(aline) .EQ. " "//CHECK//"  12345", &
        "large number and no name")
CALL OK(LEN(GetText(aline)) .EQ. LEN(" "//CHECK//"  12345"), &
        "no blanks at the end")

! Test 2: a TODO mark
aline = GetPrettyLine(no, 3_I4B, "bad", yes, "later")
CALL OK(GetText(aline) .EQ. " "//RING//"    3  bad  TODO: later", &
        "failed TODO")
CALL OK(INDEX(aline, YELLOW) .GT. 0, "failed TODO is yellow")
CALL OK(INDEX(aline, RED) .EQ. 0, "failed TODO is not red")

aline = GetPrettyLine(yes, 3_I4B, "", yes, "")
CALL OK(GetText(aline) .EQ. " "//CHECK//"    3  TODO", &
        "passed TODO without name and reason")
CALL OK(INDEX(aline, GREEN) .GT. 0, "passed TODO is green")

! Test 3: the values are below the name
aline = GetPrettyValue("got", "0.12", no)
CALL OK(GetText(aline) .EQ. REPEAT(" ", 9)//"got       0.12", &
        "value of the code")
CALL OK(INDEX(aline, RED) .GT. 0, "value of the code is red")

aline = GetPrettyValue("expected", "0.10", yes)
CALL OK(GetText(aline) .EQ. REPEAT(" ", 9)//"expected  0.10", &
        "expected value")
CALL OK(INDEX(aline, GREEN) .GT. 0, "expected value is green")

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

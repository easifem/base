!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: colors of the plan and of `Bail out!` on a terminal

PROGRAM main
USE GlobalData, ONLY: LGT
USE Test_Base, ONLY: GetPrettyText
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: GREY = "38;5;244", RED = "38;5;204"

CHARACTER(:), ALLOCATABLE :: aline

! Test 1: the plan line is grey
aline = GetPrettyText("1..4", .FALSE._LGT)
CALL OK(INDEX(aline, "1..4") .GT. 0, "plan: text")
CALL OK(INDEX(aline, GREY) .GT. 0, "plan: grey")

! Test 2: an error is red
aline = GetPrettyText("Bail out! no license", .TRUE._LGT)
CALL OK(INDEX(aline, "Bail out! no license") .GT. 0, "error: text")
CALL OK(INDEX(aline, RED) .GT. 0, "error: red")

END PROGRAM main

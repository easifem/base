!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: setDisplayProfile before the first Display call is kept

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfilePrint
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, ios
CHARACTER(120) :: line, msg

! Test 1: the first Display call keeps the profile set before it
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfilePrint, digmax=3)
CALL Display(val=1.5_DFP, msg="x=", unitNo=u)
REWIND (u)
line = ""
READ (u, "(A)", IOSTAT=ios, IOMSG=msg) line
CLOSE (u)
CALL OK(ios .EQ. 0, "one line written")
CALL OK(line .EQ. "x=1.50", "digmax kept by first Display")

END PROGRAM main

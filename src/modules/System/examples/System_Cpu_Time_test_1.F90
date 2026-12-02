!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Cpu_Time

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SystemProcess_Method, ONLY: System_Cpu_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL :: total, user, sys, t
REAL(DFP) :: s
INTEGER(I4B) :: ii

! use the processor for one second
s = 0.0_DFP
DO
  DO ii = 1, 100000
    s = s + SQRT(REAL(ii, DFP))
  END DO
  CALL CPU_TIME(t)
  IF (t .GE. 1.0) EXIT
END DO

CALL System_Cpu_Time(total, user, sys)
CALL CPU_TIME(t)

! Test 1: the total is the sum of the user time and the system time
CALL OK(ABS(total - user - sys) .LE. 1.0E-4 .AND. s .GT. 0.0_DFP, &
        "System_Cpu_Time: total")

! Test 2: the total agrees with the intrinsic CPU_TIME
CALL OK(ABS(total - t) .LE. 0.1 * t, "System_Cpu_Time: same as CPU_TIME")
END PROGRAM main

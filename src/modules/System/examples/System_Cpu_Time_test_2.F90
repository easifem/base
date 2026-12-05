!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Cpu_Time measures a time span in seconds

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SystemProcess_Method, ONLY: System_Cpu_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

! kind of the default REAL, which System_Cpu_Time uses
INTEGER, PARAMETER :: sp = KIND(1.0)
REAL(sp) :: total0, total1, user, sys, t0, t1
REAL(DFP) :: s
INTEGER(I4B) :: ii

CALL System_Cpu_Time(total0, user, sys)
CALL CPU_TIME(t0)

! use the processor for two more seconds
s = 0.0_DFP
busy: DO
  DO ii = 1, 100000
    s = s + SQRT(REAL(ii, DFP))
  END DO
  CALL CPU_TIME(t1)
  IF (t1 - t0 .GE. 2.0_sp) EXIT busy
END DO busy

CALL System_Cpu_Time(total1, user, sys)
CALL CPU_TIME(t1)

! Test 1: the span agrees with the span of CPU_TIME
CALL OK(ABS((total1 - total0) - (t1 - t0)) .LE. 0.1_sp * (t1 - t0) &
        .AND. s .GT. 0.0_DFP, "System_Cpu_Time: span in seconds")
END PROGRAM main

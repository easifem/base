!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: IMAXLOC and IMINLOC with the keyword arr
!
! Description:
!   The dummy argument was arr for reals and iarr for integers.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: IMAXLOC
USE MiscUtility, ONLY: IMINLOC
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL OK(IMAXLOC(arr=[3_I4B, 9_I4B, 1_I4B]) .EQ. 2_I4B, "IMAXLOC integer")
CALL OK(IMINLOC(arr=[3_I4B, 9_I4B, 1_I4B]) .EQ. 3_I4B, "IMINLOC integer")
CALL OK(IMAXLOC(arr=[3.0_DFP, 9.0_DFP, 1.0_DFP]) .EQ. 2_I4B, "IMAXLOC real")
CALL OK(IMINLOC(arr=[3.0_DFP, 9.0_DFP, 1.0_DFP]) .EQ. 3_I4B, "IMINLOC real")

END PROGRAM main

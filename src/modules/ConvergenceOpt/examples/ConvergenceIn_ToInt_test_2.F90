!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ConvergenceIn_ToInt(name), name with leading blanks

PROGRAM main
USE BaseType, ONLY: TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: ConvergenceIn_ToInt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: leading blanks are ignored
BLOCK
  CALL OK(ConvergenceIn_ToInt(" residual") .EQ. &
          TypeConvergenceOpt%res, "leading blank: residual")
  CALL OK(ConvergenceIn_ToInt("  SOLUTION") .EQ. &
          TypeConvergenceOpt%sol, "leading blanks: SOLUTION")
  CALL OK(ConvergenceIn_ToInt("  both ") .EQ. &
          TypeConvergenceOpt%both, "leading and trailing blanks: both")
END BLOCK

END PROGRAM main

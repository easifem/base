!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ConvergenceType_ToInt(name), name with leading blanks

PROGRAM main
USE BaseType, ONLY: TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: ConvergenceType_ToInt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: leading blanks are ignored
BLOCK
  CALL OK(ConvergenceType_ToInt(" relative") .EQ. &
          TypeConvergenceOpt%relative, "leading blank: relative")
  CALL OK(ConvergenceType_ToInt("  ABSOLUTE") .EQ. &
          TypeConvergenceOpt%absolute, "leading blanks: ABSOLUTE")
  CALL OK(ConvergenceType_ToInt("  both ") .EQ. &
          TypeConvergenceOpt%both, "leading and trailing blanks: both")
END BLOCK

END PROGRAM main

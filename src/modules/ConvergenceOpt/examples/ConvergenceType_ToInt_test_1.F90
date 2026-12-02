!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ConvergenceType_ToInt(name)

PROGRAM main
USE BaseType, ONLY: TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: ConvergenceType_ToInt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: upper case names
BLOCK
  CALL OK(ConvergenceType_ToInt("RELATIVE") .EQ. &
          TypeConvergenceOpt%relative, "RELATIVE")
  CALL OK(ConvergenceType_ToInt("ABSOLUTE") .EQ. &
          TypeConvergenceOpt%absolute, "ABSOLUTE")
  CALL OK(ConvergenceType_ToInt("BOTH") .EQ. TypeConvergenceOpt%both, &
          "BOTH")
END BLOCK

! Test 2: the case of the name does not matter
BLOCK
  CALL OK(ConvergenceType_ToInt("relative") .EQ. &
          TypeConvergenceOpt%relative, "relative")
  CALL OK(ConvergenceType_ToInt("Absolute") .EQ. &
          TypeConvergenceOpt%absolute, "Absolute")
  CALL OK(ConvergenceType_ToInt("bOtH") .EQ. TypeConvergenceOpt%both, &
          "bOtH")
END BLOCK

! Test 3: trailing blanks are ignored
BLOCK
  CALL OK(ConvergenceType_ToInt("relative   ") .EQ. &
          TypeConvergenceOpt%relative, "trailing blanks")
END BLOCK

END PROGRAM main

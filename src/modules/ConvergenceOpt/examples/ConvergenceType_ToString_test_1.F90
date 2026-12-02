!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: ConvergenceType_ToString(name, isUpper)

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: opt => TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: ConvergenceType_ToString
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: same text as ConvergenceType_ToChar, as a String
BLOCK
  TYPE(String) :: astr

  astr = ConvergenceType_ToString(opt%relative)
  CALL OK(astr%Chars() .EQ. "Relative", "Relative")
  astr = ConvergenceType_ToString(opt%absolute, isUpper=math%yes)
  CALL OK(astr%Chars() .EQ. "ABSOLUTE", "isUpper: ABSOLUTE")
  astr = ConvergenceType_ToString(opt%both, isUpper=math%no)
  CALL OK(astr%Chars() .EQ. "Both", "isUpper is false: Both")
END BLOCK

END PROGRAM main

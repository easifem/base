!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: NormType_ToString(code, isUpper)

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: opt => TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: NormType_ToString
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: same text as NormType_ToChar, as a String
BLOCK
  TYPE(String) :: astr

  astr = NormType_ToString(opt%normL1)
  CALL OK(astr%Chars() .EQ. "L1", "L1")
  astr = NormType_ToString(opt%normL2, isUpper=math%yes)
  CALL OK(astr%Chars() .EQ. "L2", "isUpper: L2")
  astr = NormType_ToString(opt%normInfinity, isUpper=math%yes)
  CALL OK(astr%Chars() .EQ. "INFINITY", "isUpper: INFINITY")
  astr = NormType_ToString(opt%normInfinity, isUpper=math%no)
  CALL OK(astr%Chars() .EQ. "Infinity", "isUpper is false: Infinity")
END BLOCK

END PROGRAM main

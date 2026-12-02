!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: NormType_ToInt(name)

PROGRAM main
USE BaseType, ONLY: opt => TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: NormType_ToInt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: upper case names
BLOCK
  CALL OK(NormType_ToInt("L1") .EQ. opt%normL1, "L1")
  CALL OK(NormType_ToInt("L2") .EQ. opt%normL2, "L2")
  CALL OK(NormType_ToInt("INFINITY") .EQ. opt%normInfinity, "INFINITY")
END BLOCK

! Test 2: the case of the name does not matter
BLOCK
  CALL OK(NormType_ToInt("l1") .EQ. opt%normL1, "l1")
  CALL OK(NormType_ToInt("l2") .EQ. opt%normL2, "l2")
  CALL OK(NormType_ToInt("Infinity") .EQ. opt%normInfinity, "Infinity")
END BLOCK

! Test 3: trailing blanks are ignored
BLOCK
  CALL OK(NormType_ToInt("L2  ") .EQ. opt%normL2, "trailing blanks")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: NormType_ToInt(name), name with leading blanks

PROGRAM main
USE BaseType, ONLY: TypeConvergenceOpt
USE ConvergenceOptUtility, ONLY: NormType_ToInt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: leading blanks are ignored
BLOCK
  CALL OK(NormType_ToInt(" l1") .EQ. TypeConvergenceOpt%normL1, &
          "leading blank: l1")
  CALL OK(NormType_ToInt("  L2") .EQ. TypeConvergenceOpt%normL2, &
          "leading blanks: L2")
  CALL OK(NormType_ToInt("  infinity ") .EQ. &
          TypeConvergenceOpt%normInfinity, &
          "leading and trailing blanks: infinity")
END BLOCK

END PROGRAM main

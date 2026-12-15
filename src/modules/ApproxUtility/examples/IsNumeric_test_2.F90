!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing isNumeric with signs, decimals, exponents and blanks

PROGRAM main
USE ApproxUtility, ONLY: isNumeric
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a sign
BLOCK
  CALL OK(isNumeric("-1"), "minus sign")
  CALL OK(isNumeric("+1"), "plus sign")
  CALL OK(.NOT. ANY(isNumeric(["-  ", "--1", "1-2"])), "wrong signs")
END BLOCK

! Test 2: a decimal point
BLOCK
  CALL OK(isNumeric("1.2"), "decimal point")
  CALL OK(isNumeric("1."), "no digit after the point")
  CALL OK(isNumeric("-.5"), "no digit before the point")
  CALL OK(.NOT. ANY(isNumeric([".    ", "1.2.3", "-.   "])), &
          "wrong decimal points")
END BLOCK

! Test 3: an exponent
BLOCK
  CALL OK(isNumeric("1e3"), "exponent")
  CALL OK(isNumeric("-2.5E+02"), "exponent with a sign")
  CALL OK(isNumeric("1.0D-3"), "exponent with the letter D")
  CALL OK(.NOT. ANY(isNumeric(["1e   ", "1e+  ", "e3   ", "1e2.5"])), &
          "wrong exponents")
END BLOCK

! Test 4: blanks
BLOCK
  CHARACTER(10) :: astr
  astr = "12"
  CALL OK(isNumeric(astr), "trailing blanks")
  CALL OK(isNumeric("  -1.5 "), "blanks at both ends")
  CALL OK(.NOT. ANY(isNumeric(["1 2", "   "])), "wrong blanks")
END BLOCK

! Test 5: isNumeric is elemental
BLOCK
  LOGICAL(LGT) :: found(3)
  found = isNumeric(["12 ", "abc", "1.5"])
  CALL OK(ALL(found .EQV. [.TRUE., .FALSE., .TRUE.]), "elemental")
END BLOCK

END PROGRAM main

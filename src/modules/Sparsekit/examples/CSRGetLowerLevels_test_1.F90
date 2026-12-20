!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the levels of a lower triangular matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetLowerLevels
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: row 3 depends on row 1. Row 4 depends on rows 1 and 2.
BLOCK
  INTEGER(I4B) :: jal(3), ial(5), nlev, lev(4), ilev(5), levnum(4)

  jal = [1, 1, 2]
  ial = [1, 1, 1, 2, 4]
  CALL CSRGetLowerLevels(4, jal, ial, nlev, lev, ilev, levnum)
  CALL OK(nlev .EQ. 2, "two levels: number of levels")
  CALL OK(ALL(levnum .EQ. [1, 1, 2, 2]), &
          "two levels: level of each row")
  CALL OK(ALL(lev .EQ. [1, 2, 3, 4]), &
          "two levels: rows in the order of their levels")
  CALL OK(ALL(ilev(1:3) .EQ. [1, 3, 5]), &
          "two levels: start of each level")
END BLOCK

! Test 2: only row 2 depends on another row, so rows 1 and 3 form level 1
BLOCK
  INTEGER(I4B) :: jal(1), ial(4), nlev, lev(3), ilev(4), levnum(3)

  jal = [1]
  ial = [1, 1, 2, 2]
  CALL CSRGetLowerLevels(3, jal, ial, nlev, lev, ilev, levnum)
  CALL OK(ALL(levnum .EQ. [1, 2, 1]), &
          "reordered rows: level of each row")
  CALL OK(ALL(lev .EQ. [1, 3, 2]), &
          "reordered rows: rows in the order of their levels")
  CALL OK(ALL(ilev(1:3) .EQ. [1, 3, 4]), &
          "reordered rows: start of each level")
END BLOCK

! Test 3: each row depends on the row before it
BLOCK
  INTEGER(I4B) :: jal(2), ial(4), nlev, lev(3), ilev(4), levnum(3)

  jal = [1, 2]
  ial = [1, 1, 2, 3]
  CALL CSRGetLowerLevels(3, jal, ial, nlev, lev, ilev, levnum)
  CALL OK(nlev .EQ. 3, "one row in each level: number of levels")
  CALL OK(ALL(levnum .EQ. [1, 2, 3]), &
          "one row in each level: level of each row")
END BLOCK

END PROGRAM main

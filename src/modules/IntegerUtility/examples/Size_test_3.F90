!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing Size for counts that rounding errors can change

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE IntegerUtility, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: known values
CALL OK(SIZE(12_I4B, 3_I4B) .EQ. 455_I4B, "Size(12, 3) = 455")
CALL OK(SIZE(11_I4B, 4_I4B) .EQ. 1365_I4B, "Size(11, 4) = 1365")
CALL OK(SIZE(12_I4B, 3_I4B, .TRUE.) .EQ. 1820_I4B, &
        "Size(12, 3, upto) = 1820")

! Test 2: Size(n, d) = Size(n - 1, d) + Size(n, d - 1)
BLOCK
  INTEGER(I4B) :: n, d
  LOGICAL(LGT) :: isok
  isok = .TRUE.
  DO d = 1_I4B, 10_I4B
    DO n = 1_I4B, 20_I4B
      isok = isok .AND. (SIZE(n, d) .EQ. &
                         SIZE(n - 1_I4B, d) + SIZE(n, d - 1_I4B))
    END DO
  END DO
  CALL OK(isok, "Size(n, d) = Size(n-1, d) + Size(n, d-1)")
END BLOCK

! Test 3: the edge cases have one tuple
CALL OK(SIZE(0_I4B, 3_I4B) .EQ. 1_I4B, "Size(0, 3) = 1")
CALL OK(SIZE(5_I4B, 0_I4B) .EQ. 1_I4B, "Size(5, 0) = 1")

END PROGRAM main

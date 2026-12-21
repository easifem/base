!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitz with known results and random vectors
!
! Description:
!   Known results for a short vector, and random vectors of many sizes. The
!   random results must be sorted, and the second argument must follow the
!   first one. Entries that are not passed must not change.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RitzSortUtility, ONLY: SortRitz
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(2), PARAMETER :: orders(4) = ["LM", "SM", "LA", "SA"]

! Test 1: known results; x2 holds the original positions
BLOCK
  REAL(DFP), PARAMETER :: x(4) = [3.0_DFP, -5.0_DFP, 1.0_DFP, -2.0_DFP]
  REAL(DFP), PARAMETER :: pos(4) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  INTEGER(I4B), PARAMETER :: perm(4, 4) = RESHAPE( &
                             [3, 4, 1, 2, 2, 1, 4, 3, &
                              2, 4, 3, 1, 1, 3, 4, 2], [4, 4])
  REAL(DFP) :: x1(4), x2(4)
  INTEGER(I4B) :: ii

  DO ii = 1, 4
    x1 = x
    x2 = pos
    CALL SortRitz(orders(ii), x1, x2)
    CALL OK(ALL(x1 .EQ. x(perm(:, ii))), orders(ii)//": known order")
    CALL OK(ALL(x2 .EQ. pos(perm(:, ii))), orders(ii)//": x2 follows x1")
  END DO
END BLOCK

! Test 2: an unknown order changes nothing
BLOCK
  REAL(DFP) :: x1(3), x2(3)
  x1 = [3.0_DFP, 1.0_DFP, 2.0_DFP]
  x2 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL SortRitz("BE", x1, x2)
  CALL OK(ALL(x1 .EQ. [3.0_DFP, 1.0_DFP, 2.0_DFP]) .AND. &
          ALL(x2 .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), "unknown order")
END BLOCK

! Test 3: all sizes 0 to 130, distinct values
CALL CheckRandom(isTies=.FALSE., label="distinct values")

! Test 4: values and magnitudes repeat
CALL CheckRandom(isTies=.TRUE., label="ties")

CONTAINS

SUBROUTINE CheckRandom(isTies, label)
  LOGICAL(LGT), INTENT(IN) :: isTies
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: maxN = 130
  REAL(DFP) :: x(maxN), pos(maxN), x1(maxN), x2(maxN), only(maxN)
  INTEGER(I4B) :: ii, n, seedSize
  LOGICAL(LGT) :: isOrder, isPair, isSingle, isTail

  CALL RANDOM_SEED(size=seedSize)
  CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])
  pos = [(REAL(ii, DFP), ii=1, maxN)]

  DO ii = 1, SIZE(orders)
    isOrder = .TRUE.
    isPair = .TRUE.
    isSingle = .TRUE.
    isTail = .TRUE.
    DO n = 0, maxN
      CALL RANDOM_NUMBER(x)
      x = 10.0_DFP * (x - 0.5_DFP)
      IF (isTies) x = ANINT(x)

      x1 = x
      x2 = pos
      only = x
      CALL SortRitz(orders(ii), x1(1:n), x2(1:n))
      CALL SortRitz(orders(ii), only(1:n))
      isOrder = isOrder .AND. IsSorted(orders(ii), x1(1:n))
      isPair = isPair .AND. IsPermutation(x2(1:n))
      IF (isPair) isPair = ALL(x1(1:n) .EQ. x(NINT(x2(1:n))))
      isSingle = isSingle .AND. ALL(only .EQ. x1)
      isTail = isTail .AND. ALL(x1(n + 1:) .EQ. x(n + 1:)) .AND. &
               ALL(x2(n + 1:) .EQ. pos(n + 1:))
    END DO
    CALL OK(isOrder, orders(ii)//", "//label//": sorted")
    CALL OK(isPair, orders(ii)//", "//label//": x2 follows x1")
    CALL OK(isSingle, orders(ii)//", "//label//": same without x2")
    CALL OK(isTail, orders(ii)//", "//label//": the rest is unchanged")
  END DO
END SUBROUTINE CheckRandom

! Checks that x is sorted for the given order
PURE FUNCTION IsSorted(which, x) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  REAL(DFP), INTENT(IN) :: x(:)
  LOGICAL(LGT) :: ans
  REAL(DFP) :: key(SIZE(x))
  INTEGER(I4B) :: m
  key = x
  IF (which(2:2) .EQ. "M") key = ABS(x)
  IF (which(1:1) .EQ. "S") key = -key
  m = SIZE(x)
  ans = ALL(key(1:m - 1) .LE. key(2:m))
END FUNCTION IsSorted

! Checks that pos is a permutation of 1, ..., SIZE(pos)
PURE FUNCTION IsPermutation(pos) RESULT(ans)
  REAL(DFP), INTENT(IN) :: pos(:)
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: jj
  ans = .TRUE.
  DO jj = 1, SIZE(pos)
    ans = ans .AND. COUNT(NINT(pos) .EQ. jj) .EQ. 1
  END DO
END FUNCTION IsPermutation

END PROGRAM main

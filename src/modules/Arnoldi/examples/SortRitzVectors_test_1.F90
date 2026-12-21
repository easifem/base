!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitzVectors with known results and random data
!
! Description:
!   Known results for a short vector, and random vectors of many sizes. The
!   random results must be sorted, and the columns must follow the
!   values. Entries that are not passed must not change.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RitzSortUtility, ONLY: SortRitzVectors
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(2), PARAMETER :: orders(4) = ["LM", "SM", "LA", "SA"]

! Test 1: known results
BLOCK
  REAL(DFP), PARAMETER :: x(4) = [3.0_DFP, -5.0_DFP, 1.0_DFP, -2.0_DFP]
  INTEGER(I4B), PARAMETER :: perm(4, 4) = RESHAPE( &
                             [3, 4, 1, 2, 2, 1, 4, 3, &
                              2, 4, 3, 1, 1, 3, 4, 2], [4, 4])
  REAL(DFP) :: x1(4), vec(3, 4), vec0(3, 4)
  INTEGER(I4B) :: ii

  vec0 = RESHAPE([(REAL(ii, DFP), ii=1, 12)], [3, 4])
  DO ii = 1, 4
    x1 = x
    vec = vec0
    CALL SortRitzVectors(orders(ii), x1, vec)
    CALL OK(ALL(x1 .EQ. x(perm(:, ii))), orders(ii)//": known order")
    CALL OK(ALL(vec .EQ. vec0(:, perm(:, ii))), &
            orders(ii)//": columns follow x")
  END DO
END BLOCK

! Test 2: an unknown order changes nothing
BLOCK
  REAL(DFP) :: x1(2), vec(1, 2)
  x1 = [2.0_DFP, 1.0_DFP]
  vec(1, :) = [1.0_DFP, 2.0_DFP]
  CALL SortRitzVectors("BE", x1, vec)
  CALL OK(ALL(x1 .EQ. [2.0_DFP, 1.0_DFP]) .AND. &
          ALL(vec(1, :) .EQ. [1.0_DFP, 2.0_DFP]), "unknown order")
END BLOCK

! Test 3: distinct values
CALL CheckRandom(isTies=.FALSE., label="distinct values")

! Test 4: values and magnitudes repeat
CALL CheckRandom(isTies=.TRUE., label="ties")

CONTAINS

! Sizes 0 to 60, with 0 to 6 rows moved in a matrix that has 6 rows
SUBROUTINE CheckRandom(isTies, label)
  LOGICAL(LGT), INTENT(IN) :: isTies
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: maxN = 60, lda = 6
  REAL(DFP) :: x(maxN), vec(lda, maxN), newX(maxN), newVec(lda, maxN)
  INTEGER(I4B) :: ii, jj, n, na, seedSize, pos(maxN)
  LOGICAL(LGT) :: isOrder, isPair, isRest

  CALL RANDOM_SEED(size=seedSize)
  CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])

  DO ii = 1, SIZE(orders)
    isOrder = .TRUE.
    isPair = .TRUE.
    isRest = .TRUE.
    DO n = 0, maxN
      DO na = 0, lda
        CALL RANDOM_NUMBER(x)
        CALL RANDOM_NUMBER(vec)
        x = 10.0_DFP * (x - 0.5_DFP)
        IF (isTies) x = ANINT(x)
        ! the first row holds the original positions
        vec(1, :) = [(REAL(jj, DFP), jj=1, maxN)]

        newX = x
        newVec = vec
        CALL SortRitzVectors(orders(ii), newX(1:n), newVec(1:na, 1:n))
        isOrder = isOrder .AND. IsSorted(orders(ii), newX(1:n))
        isRest = isRest .AND. ALL(newX(n + 1:) .EQ. x(n + 1:)) .AND. &
                 ALL(newVec(:, n + 1:) .EQ. vec(:, n + 1:)) .AND. &
                 ALL(newVec(na + 1:, :) .EQ. vec(na + 1:, :))
        IF (na .EQ. 0) CYCLE
        isPair = isPair .AND. IsPermutation(newVec(1, 1:n))
        IF (.NOT. isPair) CYCLE
        pos(1:n) = NINT(newVec(1, 1:n))
        isPair = ALL(newX(1:n) .EQ. x(pos(1:n))) .AND. &
                 ALL(newVec(1:na, 1:n) .EQ. vec(1:na, pos(1:n)))
      END DO
    END DO
    CALL OK(isOrder, orders(ii)//", "//label//": sorted")
    CALL OK(isPair, orders(ii)//", "//label//": columns follow x")
    CALL OK(isRest, orders(ii)//", "//label//": the rest is unchanged")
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

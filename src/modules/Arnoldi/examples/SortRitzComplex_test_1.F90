!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitzComplex for both storage forms
!
! Description:
!   The input is real and imaginary parts, or a complex vector. The result
!   must be sorted, and y must follow x. Values are rounded, so there are
!   many ties and conjugate pairs.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RitzSortUtility, ONLY: SortRitzComplex
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(2), PARAMETER :: orders(7) = ["LM", "SM", "LR", "SR", "LI", &
                                        "SI", "BE"]
INTEGER(I4B), PARAMETER :: maxN = 60
REAL(DFP) :: xr(maxN), xi(maxN), pos(maxN)
REAL(DFP) :: newR(maxN), newI(maxN), newY(maxN)
COMPLEX(DFPC) :: x(maxN), y(maxN), newX(maxN), newZ(maxN)
INTEGER(I4B) :: ii, jj, n, seedSize
LOGICAL(LGT) :: isPair, isPairOrder, isComplex, isComplexOrder

CALL RANDOM_SEED(size=seedSize)
CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])
pos = [(REAL(ii, DFP), ii=1, maxN)]

DO ii = 1, SIZE(orders)
  isPair = .TRUE.
  isPairOrder = .TRUE.
  isComplex = .TRUE.
  isComplexOrder = .TRUE.
  DO n = 0, maxN
    CALL RANDOM_NUMBER(xr)
    CALL RANDOM_NUMBER(xi)
    xr = ANINT(8.0_DFP * (xr - 0.5_DFP))
    xi = ANINT(8.0_DFP * (xi - 0.5_DFP))
    DO jj = 2, maxN, 4
      xr(jj) = xr(jj - 1)
      xi(jj) = -xi(jj - 1)
    END DO

    newR = xr
    newI = xi
    newY = pos
    CALL SortRitzComplex(orders(ii), newR(1:n), newI(1:n), newY(1:n))
    ! this form sorts by the size of the imaginary part
    isPairOrder = isPairOrder .AND. &
                  IsSorted(orders(ii), newR(1:n), ABS(newI(1:n)))
    isPair = isPair .AND. IsPermutation(newY(1:n)) .AND. &
             ALL(newY(n + 1:) .EQ. pos(n + 1:))
    IF (isPair) isPair = ALL(newR .EQ. xr(NINT(newY))) .AND. &
                         ALL(newI .EQ. xi(NINT(newY)))

    x = CMPLX(xr, xi, DFPC)
    y = CMPLX(pos, -pos, DFPC)
    newX = x
    newZ = y
    CALL SortRitzComplex(orders(ii), newX(1:n), newZ(1:n))
    isComplexOrder = isComplexOrder .AND. &
                     IsSorted(orders(ii), REAL(newX(1:n), DFP), &
                              AIMAG(newX(1:n)))
    newY = REAL(newZ, DFP)
    isComplex = isComplex .AND. IsPermutation(newY(1:n)) .AND. &
                ALL(newZ(n + 1:) .EQ. y(n + 1:))
    IF (isComplex) isComplex = ALL(newX .EQ. x(NINT(newY))) .AND. &
                               ALL(newZ .EQ. y(NINT(newY)))
  END DO
  CALL OK(isPairOrder, orders(ii)//": real and imaginary parts sorted")
  CALL OK(isPair, orders(ii)//": y follows the real and imaginary parts")
  CALL OK(isComplexOrder, orders(ii)//": complex vector sorted")
  CALL OK(isComplex, orders(ii)//": y follows the complex vector")
END DO

CONTAINS

! Checks that the values are sorted for the given order. The order "BE" is
! not known to the routine, so nothing may change; see the check of y.
PURE FUNCTION IsSorted(which, xr, xi) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  REAL(DFP), INTENT(IN) :: xr(:), xi(:)
  LOGICAL(LGT) :: ans
  REAL(DFP) :: key(SIZE(xr))
  INTEGER(I4B) :: m
  SELECT CASE (which(2:2))
  CASE ("M")
    key = HYPOT(xr, xi)
  CASE ("R")
    key = xr
  CASE ("I")
    key = xi
  CASE DEFAULT
    key = 0.0_DFP
  END SELECT
  IF (which(1:1) .EQ. "S") key = -key
  m = SIZE(xr)
  ans = ALL(key(1:m - 1) .LE. key(2:m) + 10.0_DFP * EPSILON(1.0_DFP))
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

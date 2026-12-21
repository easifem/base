!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitz against known results and against ARPACK
!
! Description:
!   The results must equal those of the original routine bit for bit,
!   also when the input has ties. ARPACK is linked through easifemBase.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE RitzSortUtility, ONLY: SortRitz
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_SORTR
  SUBROUTINE SSORTR(which, apply, n, x1, x2)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL32), INTENT(INOUT) :: x1(*), x2(*)
  END SUBROUTINE SSORTR
  SUBROUTINE DSORTR(which, apply, n, x1, x2)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL64), INTENT(INOUT) :: x1(*), x2(*)
  END SUBROUTINE DSORTR
END INTERFACE F77_SORTR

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

! Test 3: same as ARPACK for all sizes 0 to 130, distinct values
CALL CompareWithArpack(isTies=.FALSE., label="distinct values")

! Test 4: same as ARPACK when values and magnitudes repeat
CALL CompareWithArpack(isTies=.TRUE., label="ties")

CONTAINS

SUBROUTINE CompareWithArpack(isTies, label)
  LOGICAL(LGT), INTENT(IN) :: isTies
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: maxN = 130
  REAL(DFP) :: x(maxN), pos(maxN), new1(maxN), new2(maxN), old1(maxN), &
               old2(maxN)
  INTEGER(I4B) :: ii, n, seedSize
  LOGICAL(LGT) :: isPair, isSingle

  CALL RANDOM_SEED(size=seedSize)
  CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])
  pos = [(REAL(ii, DFP), ii=1, maxN)]

  DO ii = 1, SIZE(orders)
    isPair = .TRUE.
    isSingle = .TRUE.
    DO n = 0, maxN
      CALL RANDOM_NUMBER(x)
      x = 10.0_DFP * (x - 0.5_DFP)
      IF (isTies) x = ANINT(x)

      ! The whole arrays are compared: entries after n must not change
      new1 = x
      new2 = pos
      old1 = x
      old2 = pos
      CALL SortRitz(orders(ii), new1(1:n), new2(1:n))
      CALL F77_SORTR(orders(ii), .TRUE., n, old1, old2)
      isPair = isPair .AND. ALL(new1 .EQ. old1) .AND. ALL(new2 .EQ. old2)

      new1 = x
      old1 = x
      CALL SortRitz(orders(ii), new1(1:n))
      CALL F77_SORTR(orders(ii), .FALSE., n, old1, old2)
      isSingle = isSingle .AND. ALL(new1 .EQ. old1)
    END DO
    CALL OK(isPair, orders(ii)//", "//label//": x1 and x2 as ARPACK")
    CALL OK(isSingle, orders(ii)//", "//label//": x1 alone as ARPACK")
  END DO
END SUBROUTINE CompareWithArpack

END PROGRAM main

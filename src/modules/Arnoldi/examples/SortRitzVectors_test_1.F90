!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitzVectors against known results and against ARPACK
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
USE RitzSortUtility, ONLY: SortRitzVectors
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_SESRT
  SUBROUTINE SSESRT(which, apply, n, x, na, a, lda)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n, na, lda
    REAL(REAL32), INTENT(INOUT) :: x(*), a(lda, *)
  END SUBROUTINE SSESRT
  SUBROUTINE DSESRT(which, apply, n, x, na, a, lda)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n, na, lda
    REAL(REAL64), INTENT(INOUT) :: x(*), a(lda, *)
  END SUBROUTINE DSESRT
END INTERFACE F77_SESRT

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

! Test 3: same as ARPACK, distinct values
CALL CompareWithArpack(isTies=.FALSE., label="distinct values")

! Test 4: same as ARPACK when values and magnitudes repeat
CALL CompareWithArpack(isTies=.TRUE., label="ties")

CONTAINS

! Sizes 0 to 60, with 0 to 6 rows moved in a matrix that has 6 rows
SUBROUTINE CompareWithArpack(isTies, label)
  LOGICAL(LGT), INTENT(IN) :: isTies
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: maxN = 60, lda = 6
  REAL(DFP) :: x(maxN), vec(lda, maxN), newX(maxN), oldX(maxN), &
               newVec(lda, maxN), oldVec(lda, maxN)
  INTEGER(I4B) :: ii, n, na, seedSize
  LOGICAL(LGT) :: isX, isVec

  CALL RANDOM_SEED(size=seedSize)
  CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])

  DO ii = 1, SIZE(orders)
    isX = .TRUE.
    isVec = .TRUE.
    DO n = 0, maxN
      DO na = 0, lda
        CALL RANDOM_NUMBER(x)
        CALL RANDOM_NUMBER(vec)
        x = 10.0_DFP * (x - 0.5_DFP)
        IF (isTies) x = ANINT(x)

        ! The whole arrays are compared: rows after na and columns after n
        ! must not change
        newX = x
        oldX = x
        newVec = vec
        oldVec = vec
        CALL SortRitzVectors(orders(ii), newX(1:n), newVec(1:na, 1:n))
        CALL F77_SESRT(orders(ii), .TRUE., n, oldX, na, oldVec, lda)
        isX = isX .AND. ALL(newX .EQ. oldX)
        isVec = isVec .AND. ALL(newVec .EQ. oldVec)
      END DO
    END DO
    CALL OK(isX, orders(ii)//", "//label//": x as ARPACK")
    CALL OK(isVec, orders(ii)//", "//label//": columns as ARPACK")
  END DO
END SUBROUTINE CompareWithArpack

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SortRitzComplex against ARPACK, for both storage forms
!
! Description:
!   The results must equal those of the original routines bit for bit.
!   Values are rounded, so there are many ties and conjugate pairs.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE RitzSortUtility, ONLY: SortRitzComplex
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_SORTC
  SUBROUTINE SSORTC(which, apply, n, xr, xi, y)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL32), INTENT(INOUT) :: xr(*), xi(*), y(*)
  END SUBROUTINE SSORTC
  SUBROUTINE DSORTC(which, apply, n, xr, xi, y)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL64), INTENT(INOUT) :: xr(*), xi(*), y(*)
  END SUBROUTINE DSORTC
  SUBROUTINE CSORTC(which, apply, n, x, y)
    IMPORT :: I4B, LGT, REAL32
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    COMPLEX(REAL32), INTENT(INOUT) :: x(*), y(*)
  END SUBROUTINE CSORTC
  SUBROUTINE ZSORTC(which, apply, n, x, y)
    IMPORT :: I4B, LGT, REAL64
    CHARACTER(2), INTENT(IN) :: which
    LOGICAL(LGT), INTENT(IN) :: apply
    INTEGER(I4B), INTENT(IN) :: n
    COMPLEX(REAL64), INTENT(INOUT) :: x(*), y(*)
  END SUBROUTINE ZSORTC
END INTERFACE F77_SORTC

CHARACTER(2), PARAMETER :: orders(7) = ["LM", "SM", "LR", "SR", "LI", &
                                        "SI", "BE"]
INTEGER(I4B), PARAMETER :: maxN = 60
REAL(DFP) :: xr(maxN), xi(maxN), pos(maxN)
REAL(DFP) :: newR(maxN), newI(maxN), newY(maxN)
REAL(DFP) :: oldR(maxN), oldI(maxN), oldY(maxN)
COMPLEX(DFPC) :: newX(maxN), newZ(maxN), oldX(maxN), oldZ(maxN)
INTEGER(I4B) :: ii, jj, n, seedSize
LOGICAL(LGT) :: isPair, isComplex

CALL RANDOM_SEED(size=seedSize)
CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])
pos = [(REAL(ii, DFP), ii=1, maxN)]

DO ii = 1, SIZE(orders)
  isPair = .TRUE.
  isComplex = .TRUE.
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
    oldR = xr
    oldI = xi
    oldY = pos
    CALL SortRitzComplex(orders(ii), newR(1:n), newI(1:n), newY(1:n))
    CALL F77_SORTC(orders(ii), .TRUE., n, oldR, oldI, oldY)
    isPair = isPair .AND. ALL(newR .EQ. oldR) .AND. &
             ALL(newI .EQ. oldI) .AND. ALL(newY .EQ. oldY)

    newX = CMPLX(xr, xi, DFPC)
    newZ = CMPLX(pos, -pos, DFPC)
    oldX = newX
    oldZ = newZ
    CALL SortRitzComplex(orders(ii), newX(1:n), newZ(1:n))
    CALL F77_SORTC(orders(ii), .TRUE., n, oldX, oldZ)
    isComplex = isComplex .AND. ALL(newX .EQ. oldX) .AND. &
                ALL(newZ .EQ. oldZ)
  END DO
  CALL OK(isPair, orders(ii)//": real and imaginary parts as ARPACK")
  CALL OK(isComplex, orders(ii)//": complex vector as ARPACK")
END DO

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SymTridiagEigen against exact values and against ARPACK
!
! Description:
!   The matrices are the 1D Laplacian, random matrices, matrices that split
!   into blocks, graded matrices, and matrices with a very large or a very
!   small norm.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE SymTridiagUtility, ONLY: SymTridiagEigen
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_STQRB
  SUBROUTINE SSTQRB(n, d, e, z, work, info)
    IMPORT :: I4B, REAL32
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL32), INTENT(INOUT) :: d(*), e(*), z(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE SSTQRB
  SUBROUTINE DSTQRB(n, d, e, z, work, info)
    IMPORT :: I4B, REAL64
    INTEGER(I4B), INTENT(IN) :: n
    REAL(REAL64), INTENT(INOUT) :: d(*), e(*), z(*), work(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE DSTQRB
END INTERFACE F77_STQRB

INTEGER(I4B), PARAMETER :: maxN = 40, numCase = 6
CHARACTER(12), PARAMETER :: names(numCase) = [CHARACTER(12) :: &
                  "Laplacian", "random", "blocks", "graded", "large", "small"]
REAL(DFP), PARAMETER :: tol = 1.0E+4_DFP * EPSILON(1.0_DFP)
INTEGER(I4B) :: ii, icase, n, seedSize, info, info0
REAL(DFP) :: d(maxN), e(maxN), z(maxN), d0(maxN), e0(maxN), z0(maxN)
REAL(DFP) :: work(2 * maxN), errD, errZ, scale
LOGICAL(LGT) :: isInfo

CALL RANDOM_SEED(size=seedSize)
CALL RANDOM_SEED(put=[(1234 + 77 * ii, ii=1, seedSize)])

! Test 1: Laplacian, exact eigenvalues and last components
n = 20
d = 2.0_DFP
e = -1.0_DFP
CALL SymTridiagEigen(d(1:n), e(1:n), z(1:n), info)
CALL OK(info .EQ. 0, "Laplacian: info = 0")
d0(1:n) = [(2.0_DFP - 2.0_DFP * COS(ii * Pi / (n + 1)), ii=1, n)]
CALL OK(MAXVAL(ABS(d(1:n) - d0(1:n))) .LT. tol, "Laplacian: eigenvalues")
z0(1:n) = [(SQRT(2.0_DFP / (n + 1)) * SIN(ii * n * Pi / (n + 1)), ii=1, n)]
CALL OK(MAXVAL(ABS(ABS(z(1:n)) - ABS(z0(1:n)))) .LT. tol, &
        "Laplacian: last components")

! Test 2: sizes 1 to 40 against ARPACK
DO icase = 1, numCase
  isInfo = .TRUE.
  errD = 0.0_DFP
  errZ = 0.0_DFP
  DO n = 1, maxN
    CALL MakeMatrix(icase, d, e, scale)
    d0 = d
    e0 = e
    z = 0.0_DFP
    z0 = 0.0_DFP
    CALL SymTridiagEigen(d(1:n), e(1:n), z(1:n), info)
    CALL F77_STQRB(n, d0, e0, z0, work, info0)
    isInfo = isInfo .AND. info .EQ. info0
    errD = MAX(errD, MAXVAL(ABS(d - d0)) / scale)
    errZ = MAX(errZ, MAXVAL(ABS(ABS(z(1:n)) - ABS(z0(1:n)))))
  END DO
  CALL OK(isInfo, TRIM(names(icase))//": info as ARPACK")
  CALL OK(errD .LT. tol, TRIM(names(icase))//": eigenvalues as ARPACK")
  CALL OK(errZ .LT. 1.0E+3_DFP * tol, &
          TRIM(names(icase))//": last components as ARPACK")
END DO

CONTAINS

SUBROUTINE MakeMatrix(icase, d, e, scale)
  INTEGER(I4B), INTENT(IN) :: icase
  REAL(DFP), INTENT(OUT) :: d(:), e(:), scale

  INTEGER(I4B) :: ii

  CALL RANDOM_NUMBER(d)
  CALL RANDOM_NUMBER(e)
  scale = 1.0_DFP
  SELECT CASE (icase)
  CASE (1)
    d = 2.0_DFP
    e = -1.0_DFP
  CASE (3)
    e(3::5) = 0.0_DFP
  CASE (4)
    d = d * [(0.5_DFP**ii, ii=1, maxN)]
    e = e * [(0.5_DFP**ii, ii=1, maxN)]
  CASE (5)
    scale = SQRT(HUGE(1.0_DFP))
  CASE (6)
    scale = SQRT(TINY(1.0_DFP))
  END SELECT
  d = d * scale
  e = e * scale
END SUBROUTINE MakeMatrix

END PROGRAM main

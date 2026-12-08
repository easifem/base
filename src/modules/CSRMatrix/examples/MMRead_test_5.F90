!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing MMRead for the array format
!
! Description:
!   In the array format each data line has one value, in column-major
!   order. A general file stores all entries. A symmetric file stores
!   the lower triangle with the diagonal. A skew-symmetric file stores
!   the lower triangle without the diagonal.

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: real, general 2x2 matrix
BLOCK
  INTEGER(I4B) :: unitno, rows, cols, nnz, ierr
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
  REAL(DFP), ALLOCATABLE :: rval(:)
  CHARACTER(50) :: rep, field, symm

  unitno = OpenLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix array real general", &
    "2 2", &
    "1.0", &
    "2.0", &
    "3.0", &
    "4.0"])
  CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, &
              rows=rows, cols=cols, nnz=nnz, indx=indx, jndx=jndx, &
              rval=rval, ierr=ierr)
  CLOSE (unitno)

  CALL OK(ierr .EQ. 0, "general: ierr")
  CALL OK(nnz .EQ. 4, "general: nnz")
  CALL OK(ALL(indx .EQ. [1, 2, 1, 2]), "general: indx")
  CALL OK(ALL(jndx .EQ. [1, 1, 2, 2]), "general: jndx")
  CALL OK(MAXVAL(ABS(rval - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])) &
          .LT. tol, "general: rval")
END BLOCK

! Test 2: integer, symmetric 3x3 matrix, lower triangle stored
BLOCK
  INTEGER(I4B) :: unitno, rows, cols, nnz, ierr
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:), ival(:)
  CHARACTER(50) :: rep, field, symm

  unitno = OpenLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix array integer symmetric", &
    "3 3", &
    "11", &
    "21", &
    "31", &
    "22", &
    "32", &
    "33"])
  CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, &
              rows=rows, cols=cols, nnz=nnz, indx=indx, jndx=jndx, &
              ival=ival, ierr=ierr)
  CLOSE (unitno)

  CALL OK(ierr .EQ. 0, "symmetric: ierr")
  CALL OK(nnz .EQ. 6, "symmetric: nnz")
  CALL OK(ALL(indx .EQ. [1, 2, 3, 2, 3, 3]), "symmetric: indx")
  CALL OK(ALL(jndx .EQ. [1, 1, 1, 2, 2, 3]), "symmetric: jndx")
  CALL OK(ALL(ival .EQ. [11, 21, 31, 22, 32, 33]), "symmetric: ival")
END BLOCK

! Test 3: real, skew-symmetric 3x3 matrix, no diagonal stored
BLOCK
  INTEGER(I4B) :: unitno, rows, cols, nnz, ierr
  INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
  REAL(DFP), ALLOCATABLE :: rval(:)
  CHARACTER(50) :: rep, field, symm

  unitno = OpenLines([CHARACTER(50) :: &
    "%%MatrixMarket matrix array real skew-symmetric", &
    "3 3", &
    "1.0", &
    "2.0", &
    "3.0"])
  CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, &
              rows=rows, cols=cols, nnz=nnz, indx=indx, jndx=jndx, &
              rval=rval, ierr=ierr)
  CLOSE (unitno)

  CALL OK(ierr .EQ. 0, "skew-symmetric: ierr")
  CALL OK(nnz .EQ. 3, "skew-symmetric: nnz")
  CALL OK(ALL(indx .EQ. [2, 3, 3]), "skew-symmetric: indx")
  CALL OK(ALL(jndx .EQ. [1, 1, 2]), "skew-symmetric: jndx")
  CALL OK(MAXVAL(ABS(rval - [1.0_DFP, 2.0_DFP, 3.0_DFP])) .LT. tol, &
          "skew-symmetric: rval")
END BLOCK

CONTAINS

! Write the lines to a scratch file and return its unit, rewound
FUNCTION OpenLines(lines) RESULT(unitno)
  CHARACTER(*), INTENT(IN) :: lines(:)
  INTEGER(I4B) :: unitno

  INTEGER(I4B) :: ii

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  DO ii = 1, SIZE(lines)
    WRITE (unitno, "(A)") TRIM(lines(ii))
  END DO
  REWIND (unitno)
END FUNCTION OpenLines

END PROGRAM main

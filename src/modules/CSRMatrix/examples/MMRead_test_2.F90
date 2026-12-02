!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Testing MMRead for an integer, symmetric matrix

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitno, rows, cols, nnz
INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:), ival(:)
CHARACTER(50) :: rep, field, symm

! Write the lower triangle of a 3x3 symmetric matrix to a scratch file.
! The header words are in upper case; MMRead accepts any case.
OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
      FORM="FORMATTED")
WRITE (unitno, "(A)") "%%MatrixMarket MATRIX COORDINATE INTEGER SYMMETRIC"
WRITE (unitno, "(A)") "3 3 4"
WRITE (unitno, "(A)") "1 1 10"
WRITE (unitno, "(A)") "2 1 -7"
WRITE (unitno, "(A)") "2 2 20"
WRITE (unitno, "(A)") "3 3 30"
REWIND (unitno)

CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, rows=rows, &
            cols=cols, nnz=nnz, indx=indx, jndx=jndx, ival=ival)
CLOSE (unitno)

! Test 1: header words keep the case used in the file
BLOCK
  CALL OK(TRIM(rep) .EQ. "COORDINATE", "MMRead: rep")
  CALL OK(TRIM(field) .EQ. "INTEGER", "MMRead: field")
  CALL OK(TRIM(symm) .EQ. "SYMMETRIC", "MMRead: symm")
END BLOCK

! Test 2: size line (no comment lines in this file)
BLOCK
  CALL OK(rows .EQ. 3 .AND. cols .EQ. 3, "MMRead: rows and cols")
  CALL OK(nnz .EQ. 4, "MMRead: nnz")
END BLOCK

! Test 3: only the stored (lower) triangle is returned
BLOCK
  CALL OK(ALL(indx .EQ. [1, 2, 2, 3]), "MMRead: indx")
  CALL OK(ALL(jndx .EQ. [1, 1, 2, 3]), "MMRead: jndx")
  CALL OK(ALL(ival .EQ. [10, -7, 20, 30]), "MMRead: ival")
END BLOCK

DEALLOCATE (indx, jndx, ival)
END PROGRAM main

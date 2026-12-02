!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Testing MMRead for a real, general matrix in coordinate format

PROGRAM main
USE CSRMatrix_MatrixMarketIO, ONLY: MMRead
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitno, rows, cols, nnz
INTEGER(I4B), ALLOCATABLE :: indx(:), jndx(:)
REAL(DFP), ALLOCATABLE :: rval(:)
CHARACTER(50) :: rep, field, symm

! Write a 3x4 matrix with 4 nonzero entries to a scratch file.
! The file has two comment lines after the header.
OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
      FORM="FORMATTED")
WRITE (unitno, "(A)") "%%MatrixMarket matrix coordinate real general"
WRITE (unitno, "(A)") "% first comment line"
WRITE (unitno, "(A)") "% second comment line"
WRITE (unitno, "(A)") "3 4 4"
WRITE (unitno, "(A)") "1 1 1.5"
WRITE (unitno, "(A)") "2 3 -2.0"
WRITE (unitno, "(A)") "3 2 3.25"
WRITE (unitno, "(A)") "3 4 4.0"
REWIND (unitno)

CALL MMRead(unitno=unitno, rep=rep, field=field, symm=symm, rows=rows, &
            cols=cols, nnz=nnz, indx=indx, jndx=jndx, rval=rval)
CLOSE (unitno)

! Test 1: header words are returned as written in the file
BLOCK
  CALL OK(TRIM(rep) .EQ. "coordinate", "MMRead: rep")
  CALL OK(TRIM(field) .EQ. "real", "MMRead: field")
  CALL OK(TRIM(symm) .EQ. "general", "MMRead: symm")
END BLOCK

! Test 2: size line
BLOCK
  CALL OK(rows .EQ. 3, "MMRead: rows")
  CALL OK(cols .EQ. 4, "MMRead: cols")
  CALL OK(nnz .EQ. 4, "MMRead: nnz")
END BLOCK

! Test 3: row and column indices of the entries
BLOCK
  CALL OK(SIZE(indx) .EQ. 4 .AND. SIZE(jndx) .EQ. 4, &
          "MMRead: size of indx and jndx")
  CALL OK(ALL(indx .EQ. [1, 2, 3, 3]), "MMRead: indx")
  CALL OK(ALL(jndx .EQ. [1, 3, 2, 4]), "MMRead: jndx")
END BLOCK

! Test 4: values of the entries
BLOCK
  REAL(DFP), PARAMETER :: expected(4) = &
    [1.5_DFP, -2.0_DFP, 3.25_DFP, 4.0_DFP]
  CALL OK(SIZE(rval) .EQ. 4, "MMRead: size of rval")
  CALL OK(ALL(ABS(rval - expected) .LT. 1.0E-10_DFP), "MMRead: rval")
END BLOCK

DEALLOCATE (indx, jndx, rval)
END PROGRAM main

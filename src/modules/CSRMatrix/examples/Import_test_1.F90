!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Import a CSR matrix from a Matrix Market file
!
! Description:
!   Small Matrix Market files are written, then read with Import.
!   The checks cover the size, the CSR arrays and the matrix property
!   of a general and a symmetric matrix, a matrix with more columns
!   than rows, and a file that does not exist.
!
!   The matrix of Test 1 is
!
!   | 1 0 2 |
!   | 0 3 0 |
!   | 4 0 5 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: IMPORT
USE CSRMatrix_Method, ONLY: SPARSE_FMT_COO
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: general real matrix
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_1_a.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "% a 3 by 3 matrix", &
    "3 3 5", &
    "1 1 1.0", &
    "1 3 2.0", &
    "2 2 3.0", &
    "3 1 4.0", &
    "3 3 5.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 3, "general: nrow")
  CALL OK(mat%csr%ncol .EQ. 3, "general: ncol")
  CALL OK(mat%csr%nnz .EQ. 5, "general: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 4, 6]), "general: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 3, 2, 1, 3]), "general: JA")
  CALL OK(MAXVAL(ABS(mat%A - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                              5.0_DFP])) .LT. tol, "general: A")
  CALL OK(TRIM(mat%matrixProp) .EQ. "UNSYM", "general: matrixProp")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 2: symmetric matrix, the property is set to SYM
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_1_b.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real symmetric", &
    "2 2 3", &
    "1 1 2.0", &
    "2 1 -1.0", &
    "2 2 2.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 2, "symmetric: nrow")
  CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "symmetric: matrixProp")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 3: more columns than rows, ncol comes from the file
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_1_c.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "2 4 2", &
    "1 1 1.0", &
    "2 2 2.0"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 2, "rectangular: nrow")
  CALL OK(mat%csr%ncol .EQ. 4, "rectangular: ncol")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 4: missing file, the matrix is not changed
! (an error message is printed)
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL IMPORT(obj=mat, fileName="Import_test_1_missing.mtx", &
              matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 0, "missing file: nrow")
  CALL OK(.NOT. ALLOCATED(mat%A), "missing file: A")
END BLOCK

CONTAINS

! Write the lines to a new file
SUBROUTINE WriteFile(fname, lines)
  CHARACTER(*), INTENT(IN) :: fname
  CHARACTER(*), INTENT(IN) :: lines(:)

  INTEGER(I4B) :: unitNo, ii

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  DO ii = 1, SIZE(lines)
    WRITE (unitNo, "(A)") TRIM(lines(ii))
  END DO
  CLOSE (unitNo)
END SUBROUTINE WriteFile

! Delete a file
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname

  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

END PROGRAM main

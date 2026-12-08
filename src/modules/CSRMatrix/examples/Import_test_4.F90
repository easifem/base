!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Import of integer and pattern files, and of bad files
!
! Description:
!   An integer file gives real values. A pattern file gives the value
!   1 for each entry. A complex file, a bad header and a file with
!   fewer entries than its size line give an error message, and the
!   matrix is not changed.
!
!   The matrix of Test 1 is
!
!   | 1 0 |
!   | 0 2 |
!   | 3 0 |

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

! Test 1: integer field, values converted to real
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_4_a.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate integer general", &
    "3 2 3", &
    "1 1 1", &
    "2 2 2", &
    "3 1 3"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nrow .EQ. 3, "integer: nrow")
  CALL OK(mat%csr%nnz .EQ. 3, "integer: nnz")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 1]), "integer: JA")
  CALL OK(MAXVAL(ABS(mat%A - [1.0_DFP, 2.0_DFP, 3.0_DFP])) .LT. tol, &
          "integer: A")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 2: pattern field, each value is 1
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fname = "Import_test_4_b.mtx"

  CALL WriteFile(fname, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate pattern general", &
    "2 3 3", &
    "1 2", &
    "2 1", &
    "2 3"])

  CALL IMPORT(obj=mat, fileName=fname, matFormat=SPARSE_FMT_COO)

  CALL OK(mat%csr%nnz .EQ. 3, "pattern: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 4]), "pattern: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [2, 1, 3]), "pattern: JA")
  CALL OK(MAXVAL(ABS(mat%A - 1.0_DFP)) .LT. tol, "pattern: A")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fname)
END BLOCK

! Test 3: bad files give an error and do not change the matrix
! (error messages are printed)
BLOCK
  TYPE(CSRMatrix_) :: mat
  CHARACTER(*), PARAMETER :: fgood = "Import_test_4_c.mtx"
  CHARACTER(*), PARAMETER :: fbad = "Import_test_4_d.mtx"

  CALL WriteFile(fgood, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "2 2 2", &
    "1 1 1.0", &
    "2 2 2.0"])
  CALL IMPORT(obj=mat, fileName=fgood, matFormat=SPARSE_FMT_COO)

  ! complex field
  CALL WriteFile(fbad, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate complex general", &
    "3 3 1", &
    "1 1 1.0 0.0"])
  CALL IMPORT(obj=mat, fileName=fbad, matFormat=SPARSE_FMT_COO)
  CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
          "complex: obj not changed")

  ! bad header
  CALL WriteFile(fbad, [CHARACTER(50) :: &
    "%%MatrixMarket vector coordinate real general", &
    "3 3 1", &
    "1 1 1.0"])
  CALL IMPORT(obj=mat, fileName=fbad, matFormat=SPARSE_FMT_COO)
  CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
          "bad header: obj not changed")

  ! fewer entries than the size line gives
  CALL WriteFile(fbad, [CHARACTER(50) :: &
    "%%MatrixMarket matrix coordinate real general", &
    "3 3 4", &
    "1 1 1.0", &
    "2 2 2.0"])
  CALL IMPORT(obj=mat, fileName=fbad, matFormat=SPARSE_FMT_COO)
  CALL OK(mat%csr%nrow .EQ. 2 .AND. mat%csr%nnz .EQ. 2, &
          "short file: obj not changed")
  CALL OK(MAXVAL(ABS(mat%A - [1.0_DFP, 2.0_DFP])) .LT. tol, &
          "short file: A not changed")

  CALL DEALLOCATE(mat)
  CALL DeleteFile(fgood)
  CALL DeleteFile(fbad)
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

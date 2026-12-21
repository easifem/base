!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetCompactRow_ copies the stored entries of a row
!
! The matrix is rectangular, and row 2 is empty.
!
! | 1 2 0 0 0 |
! | 0 0 0 0 0 |
! | 4 0 3 0 5 |
! | 0 0 6 0 0 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetCompactRow_
USE CSRMatrix_Method, ONLY: GetMaxNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: VALUE(:)
INTEGER(I4B), ALLOCATABLE :: icol(:)
INTEGER(I4B) :: tsize

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 3, 6, 7], JA=[1, 2, 3, 1, 5, 3], ncol=5)

! GetMaxNNZ gives a size that is enough for every row
ALLOCATE (VALUE(GetMaxNNZ(mat, 1)), icol(GetMaxNNZ(mat, 1)))

! Test 1: row 1, the rest of the arrays does not change
VALUE = -1.0_DFP
icol = -1
CALL GetCompactRow_(obj=mat, irow=1, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(tsize .EQ. 2, "row 1: tsize")
CALL OK(ALL(VALUE .EQ. [1.0_DFP, 2.0_DFP, -1.0_DFP]), "row 1: VALUE")
CALL OK(ALL(icol .EQ. [1, 2, -1]), "row 1: icol")

! Test 2: an empty row
VALUE = -1.0_DFP
icol = -1
CALL GetCompactRow_(obj=mat, irow=2, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(tsize .EQ. 0, "row 2: tsize")
CALL OK(ALL(VALUE .EQ. -1.0_DFP) .AND. ALL(icol .EQ. -1), &
        "row 2: arrays are not changed")

! Test 3: Initiate sorted the columns of row 3
CALL GetCompactRow_(obj=mat, irow=3, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(tsize .EQ. 3, "row 3: tsize")
CALL OK(ALL(VALUE .EQ. [4.0_DFP, 3.0_DFP, 5.0_DFP]), "row 3: VALUE")
CALL OK(ALL(icol .EQ. [1, 3, 5]), "row 3: icol")

! Test 4: the last row
CALL GetCompactRow_(obj=mat, irow=4, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(tsize .EQ. 1, "row 4: tsize")
CALL OK(VALUE(1) .EQ. 6.0_DFP .AND. icol(1) .EQ. 3, "row 4: entry")

! Test 5: the entries of an unsorted row keep their storage order
mat%csr%JA(3:5) = [3, 1, 5]
mat%A(3:5) = [3.0_DFP, 4.0_DFP, 5.0_DFP]
CALL GetCompactRow_(obj=mat, irow=3, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(ALL(VALUE .EQ. [3.0_DFP, 4.0_DFP, 5.0_DFP]), "unsorted row: VALUE")
CALL OK(ALL(icol .EQ. [3, 1, 5]), "unsorted row: icol")

#ifdef DEBUG_VER
! Test 6: a wrong row and short arrays give tsize = 0
VALUE = -1.0_DFP
icol = -1
CALL GetCompactRow_(obj=mat, irow=5, VALUE=VALUE, icol=icol, tsize=tsize)
CALL OK(tsize .EQ. 0, "irow out of range: tsize")
CALL GetCompactRow_(obj=mat, irow=3, VALUE=VALUE(1:2), icol=icol, &
                    tsize=tsize)
CALL OK(tsize .EQ. 0, "VALUE too short: tsize")
CALL GetCompactRow_(obj=mat, irow=3, VALUE=VALUE, icol=icol(1:2), &
                    tsize=tsize)
CALL OK(tsize .EQ. 0, "icol too short: tsize")
CALL OK(ALL(VALUE .EQ. -1.0_DFP) .AND. ALL(icol .EQ. -1), &
        "errors: arrays are not changed")
#endif

CALL DEALLOCATE (mat)
END PROGRAM main

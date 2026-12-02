!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Read entries of the value array A by their position: the
! functions GetSingleValue and Get, and the subroutines GetValue
!
! Description:
!   The matrix below is stored row by row, so A = [11, 12, 21, 22, 23,
!   32, 33, 34, 43, 44]. The routines return A(indx), where indx is the
!   position in A (not a row or column index).
!
!   | 11 12  .  . |
!   | 21 22 23  . |
!   |  . 32 33 34 |
!   |  .  . 43 44 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Get
USE CSRMatrix_Method, ONLY: GetSingleValue
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
INTEGER(I4B), PARAMETER :: IA(5) = [1, 3, 6, 9, 11]
INTEGER(I4B), PARAMETER :: JA(10) = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]
REAL(DFP), PARAMETER :: A(10) = REAL([11, 12, 21, 22, 23, 32, 33, 34, &
                                      43, 44], DFP)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)

! Test 1: GetSingleValue and Get return one entry of A
BLOCK
  CALL OK(ABS(GetSingleValue(mat, 1_I4B) - 11.0_DFP) .LT. tol, &
          "GetSingleValue: A(1)")
  CALL OK(ABS(GetSingleValue(mat, 7_I4B) - 33.0_DFP) .LT. tol, &
          "GetSingleValue: A(7)")
  CALL OK(ABS(Get(mat, 10_I4B) - 44.0_DFP) .LT. tol, "Get: A(10)")
END BLOCK

! Test 2: Get with an array of positions returns several entries
BLOCK
  REAL(DFP) :: ans(3)

  ans = Get(mat, [2_I4B, 5_I4B, 9_I4B])
  CALL OK(ALL(ABS(ans - [12.0_DFP, 23.0_DFP, 43.0_DFP]) .LT. tol), &
          "Get: A([2, 5, 9])")
END BLOCK

! Test 3: GetValue with one position (subroutine form)
BLOCK
  REAL(DFP) :: ans

  ans = 0.0_DFP
  CALL GetValue(obj=mat, indx=6_I4B, ans=ans)
  CALL OK(ABS(ans - 32.0_DFP) .LT. tol, "GetValue: A(6)")
END BLOCK

! Test 4: GetValue with an array of positions returns tsize entries;
! ans may be larger than indx
BLOCK
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize

  ans = -1.0_DFP
  CALL GetValue(obj=mat, indx=[1_I4B, 4_I4B, 8_I4B], ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetValue: tsize")
  CALL OK(ALL(ABS(ans(1:3) - [11.0_DFP, 22.0_DFP, 34.0_DFP]) .LT. tol), &
          "GetValue: A([1, 4, 8])")
  CALL OK(ALL(ABS(ans(4:5) + 1.0_DFP) .LT. tol), &
          "GetValue: entries after tsize are not changed")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

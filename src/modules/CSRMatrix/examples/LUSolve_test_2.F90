!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: LUSolve rejects sol or factors of a wrong size
!
! Description:
!   The factors of a 3 x 3 matrix come from getILUT. LUSolve is called
!   with `sol` shorter than `rhs`, and with `rhs` longer than the
!   factored matrix. Each call must write an error message and leave
!   `sol` unchanged. A correct call still solves A x = b. Before the
!   fix the sizes were not checked, and SPARSKIT read and wrote out of
!   bounds (easifem/base#980). The error messages on stderr are
!   expected.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LUSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: A(7) = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, &
                                3.0_DFP, 1.0_DFP, 6.0_DFP]
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 5, 8]
INTEGER(I4B), PARAMETER :: JA(7) = [1, 3, 1, 2, 1, 2, 3]
REAL(DFP), PARAMETER :: Ad(3, 3) = RESHAPE([ &
                        4.0_DFP, 2.0_DFP, 3.0_DFP, &
                        0.0_DFP, 5.0_DFP, 1.0_DFP, &
                        1.0_DFP, 0.0_DFP, 6.0_DFP], [3, 3])
!! dense copy of the CSR matrix, given column by column

TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: alu(:)
INTEGER(I4B), ALLOCATABLE :: jlu(:), ju(:)

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
CALL getILUT(obj=mat, ALU=alu, JLU=jlu, JU=ju, lfil=3, droptol=0.0_DFP)

! Test 1: sol is shorter than rhs
BLOCK
  REAL(DFP) :: x(2), b(3)

  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 7.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  CALL OK(ALL(x .EQ. 7.0_DFP), "LUSolve, SIZE(sol) < SIZE(rhs)")
END BLOCK

! Test 2: rhs is longer than the factored matrix
BLOCK
  REAL(DFP) :: x(5), b(5)

  b = 1.0_DFP
  x = 7.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  CALL OK(ALL(x .EQ. 7.0_DFP), "LUSolve, factors of a smaller matrix")
  x = 7.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju, &
               isTranspose=.TRUE._LGT)
  CALL OK(ALL(x .EQ. 7.0_DFP), &
          "LUSolve, isTranspose, factors of a smaller matrix")
END BLOCK

! Test 3: correct sizes, sol longer than rhs is allowed
BLOCK
  REAL(DFP) :: x(4), b(3)

  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  x = 0.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x(1:3)) - b)) .LT. tol, &
          "LUSolve, correct sizes: A x = b")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

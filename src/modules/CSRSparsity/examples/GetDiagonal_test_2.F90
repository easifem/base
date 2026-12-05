!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: GetDiagonal for a pattern without allocated idiag
!
! Description:
!   Uses the 3 by 3 matrix
!
!     1  .  2
!     .  3  .
!     4  .  5
!
!   with isDiagStored = .FALSE. and obj%idiag not allocated. Such a
!   pattern is not made by Initiate. It comes from code that fills the
!   components directly, for example an HDF5 import (easifem/base#1070).
!
!   GetDiagonal(obj, A, diag) must allocate obj%idiag, store the
!   positions of the diagonal, set isDiagStored, and return the
!   diagonal [1, 3, 5].

PROGRAM main
USE BaseType, ONLY: CSRSparsity_
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: GetDiagonal
USE CSRSparsity_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 4, 6]
INTEGER(I4B), PARAMETER :: JA(5) = [1, 3, 2, 1, 3]
REAL(DFP), PARAMETER :: A(5) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                5.0_DFP]

! Test 1: idiag deallocated after Initiate
BLOCK
  TYPE(CSRSparsity_) :: csr
  REAL(DFP), ALLOCATABLE :: diag(:)

  CALL Initiate(obj=csr, IA=IA, JA=JA)
  DEALLOCATE (csr%idiag)
  csr%isDiagStored = .FALSE.

  CALL GetDiagonal(obj=csr, A=A, diag=diag)
  CALL OK(ALL(ABS(diag - [1.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "no idiag: diag")
  CALL OK(ALLOCATED(csr%idiag), "no idiag: idiag allocated")
  CALL OK(ALL(csr%idiag .EQ. [1, 3, 5]), "no idiag: idiag")
  CALL OK(csr%isDiagStored, "no idiag: isDiagStored")
  CALL DEALLOCATE (csr)
END BLOCK

! Test 2: components filled directly, without Initiate
BLOCK
  TYPE(CSRSparsity_) :: csr
  REAL(DFP), ALLOCATABLE :: diag(:)

  csr%nrow = 3
  csr%ncol = 3
  csr%nnz = 5
  csr%IA = IA
  csr%JA = JA

  CALL GetDiagonal(obj=csr, A=A, diag=diag)
  CALL OK(ALL(ABS(diag - [1.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "filled directly: diag")
  CALL OK(ALL(csr%idiag .EQ. [1, 3, 5]), "filled directly: idiag")

  ! Test 3: the second call reads the stored positions
  CALL GetDiagonal(obj=csr, A=2.0_DFP * A, diag=diag)
  CALL OK(ALL(ABS(diag - [2.0_DFP, 6.0_DFP, 10.0_DFP]) .LT. tol), &
          "filled directly: diag, second call")
END BLOCK

END PROGRAM main

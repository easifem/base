! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!
! Linear Solver name
! - GESV
! - GESVX
! - GESVXX
! - GELS
! - GELSD
! - GELSS
! - GELSY
! - GETSLS

MODULE GE_LinearSolveMethods
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: Solve
PUBLIC :: LinSolve

!----------------------------------------------------------------------------
!                                                   Solve@LinearSolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: This function solves Ax=b using lapack, A can be square or rect
!
!# Introduction
!
! This function solves Ax=b using LAPACK. A can be a square matrix or
! rectangular matrix.
!
! This routine creates a copy of A and B. So do not use it for large
! systems.
!
! `SolverName` selects the LAPACK routine:
!
! - `GESV`: LU factorization. Default when A is square. A must be square.
! - `GELS`: QR or LQ factorization. Default when A is not square. A must
!   have full rank.
! - `GELSD`: SVD (divide and conquer). A may be rank-deficient.
! - `GELSS`: SVD. A may be rank-deficient.
! - `GELSY`: QR factorization with column pivoting. A may be
!   rank-deficient. It is often faster than `GELSD` and `GELSS`.
!
! The name is not case-sensitive. A square A may also use the least
! squares solvers, for example when it is singular.
!
! `GELSD`, `GELSS` and `GELSY` give the minimum-norm solution. They
! return the effective rank in `RANK`. `GELSD` and `GELSS` also return
! the singular values in `S`.
!
! If `isTranspose` is true, the routine solves $A^{T} x = b$. Then `B` has
! `SIZE(A, 2)` rows and `X` has `SIZE(A, 1)` rows.
!
! If `SolverName` is unknown, or `GESV` gets a rectangular A, the routine
! prints an error. Then it sets `info = -1000`, or stops if `info` is
! absent.
!
!## GESV
!
! GESV computes the solution to a real system of linear equations
!
!$$
! Ax = y,
!$$
!
!  The LU decomposition with partial pivoting and row interchanges is
!  used to factor A as
!
!$$
! A = P * L * U,
!$$
!
!  where P is a permutation matrix, L is unit lower triangular, and U is
!  upper triangular.  The factored form of A is then used to solve the
!  system of equations A * X = B.
!
!## GELS
!
! GELS solves overdetermined or underdetermined systems for GE matrices using
! QR or LQ factorization.
!
!@note
! Note that matrix A should have full rank.
!@endnote
!
! If `isTranspose` is false then we solve $Ax=y$.
!
! In this case, if
! the number of rows are greater than number of columns (more equations)
! then we solve a least square problem (by using GEQRF) of
!
!$$
! min \Vert y-Ax \Vert
!$$
!
! When number of rows are lesser than the number of columns we have an
! underdetermined system. And we obtain the minimum norm solution
! of an underdetermined system $Ax=y$ (by using GELQF).
!
! When `isTranspose` is true then we solve $A^T x = y$. Here if number of rows
! are greater than the number of cols, then we have underdetermined system
! If number of rows of A is lesser than the number of columns of A, then
! we solve a least square system.
!
!## GELSD
!
!  DGELSD computes the minimum-norm solution to a real linear least
!  squares problem:
!
!$$
!  min \Vert b - A*x \Vert_{2}
!$$
!
! by using the singular value decomposition (SVD) of A.
! A is an M-by-N matrix which may be rank-deficient.
!
!
!  The problem is solved in three steps:
!  (1) Reduce the coefficient matrix A to bidiagonal form with
!      Householder transformations, reducing the original problem
!      into a "bidiagonal least squares problem" (BLS)
!  (2) Solve the BLS using a divide and conquer approach.
!  (3) Apply back all the Householder transformations to solve
!      the original least squares problem.
!
!  The effective rank of A is determined by treating as zero those
!  singular values which are less than RCOND times the largest singular
!  value.
!
!  The divide and conquer algorithm makes very mild assumptions about
!  floating point arithmetic. It will work on machines with a guard
!  digit in add/subtract, or on those binary machines without guard
!  digits which subtract like the Cray X-MP, Cray Y-MP, Cray C-90, or
!  Cray-2. It could conceivably fail on hexadecimal or decimal machines
!  without guard digits, but we know of none.
!
!## GELSS
!
! GELSS solves overdetermined or underdetermined systems for GE matrices
!
!DGELSS computes the minimum norm solution to a real linear least
!  squares problem:
!
!$$
!  min \Vert b - A*x \Vert_{2}
!$$
!
!  using the singular value decomposition (SVD) of A. A is an M-by-N
!  matrix which may be rank-deficient.
!
!  The effective rank of A is determined by treating as zero those
!  singular values which are less than RCOND times the largest singular
!  value.
!
!## GELSY
!
! GELSY computes the minimum-norm solution of
!
!$$
!  min \Vert b - A*x \Vert_{2}
!$$
!
! by a complete orthogonal factorization of A. First it computes a QR
! factorization with column pivoting, $A P = Q R$. The leading block of R
! whose estimated condition number is less than `1/RCOND` gives the
! effective rank. The rest of R is treated as zero.
!
! For `GELSY`, `RCOND` must be positive. Its default is
! `100 * EPSILON(1.0_DFP)`. For `GELSD` and `GELSS`, a negative `RCOND`
! means machine precision.
!
!@note
! Note that this routine creates a copy of A and b and then find x.
! This is because DGESV modifies the entries of A and b.
! Therefore, when A is large this routine should be avoided.
!@endnote
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/Solve_test_1.F90)
! - [test 2](|base|Lapack/examples/Solve_test_2.F90)

INTERFACE Solve
  MODULE SUBROUTINE ge_solve_1(X, A, B, IPIV, SolverName, isTranspose, RANK, &
    & RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: X(:)
      !! Unknown vector
    REAL(DFP), INTENT(IN) :: A(:, :)
      !! General square matrix
    REAL(DFP), INTENT(IN) :: B(:)
      !! RHS of Ax=B
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! Used for GESV
    ! IPIV is INTEGER array, dimension (N)
    ! The pivot indices that define the permutation matrix P;
    ! row i of the matrix was interchanged with row IPIV(i).
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve $A^{T} x = y$
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
      !! Used in case of GELSD, GELSS and GELSY
      !! The effective rank of A, i.e., the number of singular values
      !! which are greater than RCOND*S(1).
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
      !! RCOND is used to determine the effective rank of A.
      !! Singular values S(i) <= RCOND*S(1) are treated as zero.
      !! If RCOND < 0, machine precision is used instead.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    !! Used in case of GELSD and GELSS
    !! S is DOUBLE PRECISION array, dimension (min(M,N))
    !! The singular values of A in decreasing order.
    !! The condition number of A in the 2-norm = S(1)/S(min(m,n)).
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_solve_1
END INTERFACE Solve

!----------------------------------------------------------------------------
!                                                  Solve@LinearSolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: This function solves Ax=b using lapack DGESV x and b are 2d arrays
!
!# Introduction
!
!
! This function solves Ax=b using LAPACK. A can be a square or rectangle
! matrix. In this case we have several RHS denoted by B matrix.
!
! All other things are same as `ge_solve_1`.
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/Solve_test_1.F90)

INTERFACE Solve
  MODULE SUBROUTINE ge_solve_2(X, A, B, IPIV, SolverName, isTranspose, RANK, &
    & RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: X(:, :)
      !! Unknown vector
    REAL(DFP), INTENT(IN) :: A(:, :)
      !! General square matrix
    REAL(DFP), INTENT(IN) :: B(:, :)
      !! RHS of Ax=B
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! inverse of permuation
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve A^T x = y.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_solve_2
END INTERFACE Solve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary: Solve Ax=Y
!
!# Introduction
!
! This routine is same as `ge_solve_1` with following difference.
!
! In this subroutine we do not make copy of A. Therefore A will be
! modified on return. Note that B will not be modified as we still
! make a copy of B.
!
!
!## GESV
!
! On entry, the N-by-N coefficient matrix A.
! On exit, the factors L and U from the factorization
! A = P*L*U; the unit diagonal elements of L are not stored.
!
!## GELS
!
!           On entry, the M-by-N matrix A.
!           On exit,
!             if M >= N, A is overwritten by details of its QR
!                        factorization as returned by DGEQRF;
!             if M <  N, A is overwritten by details of its LQ
!                        factorization as returned by DGELQF.
!
!## GELSD
!
! On entry, the M-by-N matrix A.
! On exit, A has been destroyed.
!
!## GELSS
!
! On entry, the M-by-N matrix A.
! On exit, the first min(m,n) rows of A are overwritten with
! its right singular vectors, stored rowwise.
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/LinSolve_test_1.F90)

INTERFACE LinSolve
  MODULE SUBROUTINE ge_linsolve_1(X, A, B, IPIV, SolverName, &
    & isTranspose, RANK, RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: X(:)
      !! Unknown vector solution
    REAL(DFP), INTENT(INOUT) :: A(:, :)
      !! General square/rectangle matrix, it will be modified on return
    REAL(DFP), INTENT(IN) :: B(:)
      !! RHS of Ax=B
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! Used for GESV
      !! IPIV is INTEGER array, dimension (N)
      !! The pivot indices that define the permutation matrix P;
      !! row i of the matrix was interchanged with row IPIV(i).
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve $A^{T} x = y$
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
      !! Used in case of GELSD, GELSS and GELSY
      !! The effective rank of A, i.e., the number of singular values
      !! which are greater than RCOND*S(1).
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
      !! RCOND is used to determine the effective rank of A.
      !! Singular values S(i) <= RCOND*S(1) are treated as zero.
      !! If RCOND < 0, machine precision is used instead.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    !! Used in case of GELSD and GELSS
    !! S is DOUBLE PRECISION array, dimension (min(M,N))
    !! The singular values of A in decreasing order.
    !! The condition number of A in the 2-norm = S(1)/S(min(m,n)).
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_linsolve_1
END INTERFACE LinSolve

!----------------------------------------------------------------------------
!                                               LinSolve@LinearSolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: This function solves Ax=b using lapack DGESV x and b are 2d arrays
!
!# Introduction
!
!
! This function solves Ax=b using LAPACK. A can be a square or rectangle
! matrix. In this case we have several RHS denoted by B matrix.
!
! All other things are same as `ge_solve_1`.
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/LinSolve_test_1.F90)

INTERFACE LinSolve
  MODULE SUBROUTINE ge_linsolve_2(X, A, B, IPIV, SolverName, isTranspose, &
    & RANK, RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: X(:, :)
      !! Unknown vector or solution
    REAL(DFP), INTENT(INOUT) :: A(:, :)
      !! General square/ rectangle matrix, its content will be destroyed
    REAL(DFP), INTENT(IN) :: B(:, :)
      !! RHS of Ax=B
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! inverse of permuation
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve A^T x = y.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_linsolve_2
END INTERFACE LinSolve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary:Solve Ax=b
!
!# Introduction
!
! This routine is same as `ge_linsolve_1` with following changes
!
! We do not make any copy of B. The solution is returned in B. This
! means B will be destroyed on return.
!
! B needs at least `MAX(SIZE(A,1), SIZE(A,2))` entries, because LAPACK
! stores the right hand side and the solution in the same array. On entry
! the first `SIZE(A,1)` entries hold the right hand side (`SIZE(A,2)` if
! `isTranspose` is true). On return the first `SIZE(A,2)` entries hold the
! solution (`SIZE(A,1)` if `isTranspose` is true).
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/LinSolve_test_1.F90)

INTERFACE LinSolve
  MODULE SUBROUTINE ge_linsolve_3(A, B, IPIV, SolverName, &
    & isTranspose, RANK, RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: A(:, :)
      !! General square/ rectangle matrix, its content will be modified on
      !! return
    REAL(DFP), INTENT(INOUT) :: B(:)
      !! RHS of Ax=B, it will contain the solution on return
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! Used for GESV
    ! IPIV is INTEGER array, dimension (N)
    ! The pivot indices that define the permutation matrix P;
    ! row i of the matrix was interchanged with row IPIV(i).
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve $A^{T} x = y$
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
      !! Used in case of GELSD, GELSS and GELSY
      !! The effective rank of A, i.e., the number of singular values
      !! which are greater than RCOND*S(1).
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
      !! RCOND is used to determine the effective rank of A.
      !! Singular values S(i) <= RCOND*S(1) are treated as zero.
      !! If RCOND < 0, machine precision is used instead.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    !! Used in case of GELSD and GELSS
    !! S is DOUBLE PRECISION array, dimension (min(M,N))
    !! The singular values of A in decreasing order.
    !! The condition number of A in the 2-norm = S(1)/S(min(m,n)).
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_linsolve_3
END INTERFACE LinSolve

INTERFACE Solve
  MODULE PROCEDURE ge_linsolve_3
END INTERFACE Solve

!----------------------------------------------------------------------------
!                                               LinSolve@LinearSolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary: Solve Ax=y
!
!# Introduction
!
! This routien is same as `ge_linsolve_2` with following difference
!
! In this routine we do not create copy of B, ans sol is returned in B.
! This means B will be changed on return.
!
! B needs at least `MAX(SIZE(A,1), SIZE(A,2))` rows, as in
! `ge_linsolve_3`.
!
! Changes:
!   - 2026-12-22: Add GELSY. Fix rectangular solves and the transpose of
!     a square matrix. A square matrix may use a least squares solver.
!
! Examples
!
! - [test 1](|base|Lapack/examples/LinSolve_test_1.F90)

INTERFACE LinSolve
  MODULE SUBROUTINE ge_linsolve_4(A, B, IPIV, SolverName, isTranspose, &
    & RANK, RCOND, S, info)
    REAL(DFP), INTENT(INOUT) :: A(:, :)
      !! General square/rectangle matrix, its content will be modifie
      !! on return
    REAL(DFP), INTENT(INOUT) :: B(:, :)
      !! RHS of Ax=B, it will be modified such that it contains solution on
      !! return
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
      !! inverse of permuation
    CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
      !! GESV, GELS, GELSD, GELSS or GELSY
      !! Default is GESV for a square A and GELS otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
      !! If true then we solve A^T x = y.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
    REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
    REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, LAPACK error flag otherwise
    !! -1000 for an unknown SolverName or GESV with a rectangular A.
  END SUBROUTINE ge_linsolve_4
END INTERFACE LinSolve

INTERFACE Solve
  MODULE PROCEDURE ge_linsolve_4
END INTERFACE Solve

END MODULE GE_LinearSolveMethods

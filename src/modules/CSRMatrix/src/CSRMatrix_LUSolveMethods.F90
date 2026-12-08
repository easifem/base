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

MODULE CSRMatrix_LUSolveMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE

PRIVATE
PUBLIC :: LUSOLVE
PUBLIC :: LUTSOLVE

!----------------------------------------------------------------------------
!                                                    LUSOLVE@LUsolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Solves the system `LU x = y` using an incomplete LU factor.
!
! Solves `LU x = y` for `x`.
! The arrays `alu`, `jlu` and `ju` hold the factors `L` and `U`
! in modified sparse row (MSR) format.
! The ILUT factorization routines create these arrays.
!
! If `isTranspose` is present and true, it solves `(LU)^T x = y` instead.
! The result is the same as calling [[LUTSOLVE]].
!
! @note
! The size of `rhs` sets the number of unknowns `n`.
! `sol` must have at least `n` entries, and the factors must belong to
! a matrix with `n` rows. Otherwise the routine writes an error message
! and returns without changing `sol`.
! @endnote
!
! Changes:
!   - 2026-12-08: the sizes of `sol` and of the factors are checked,
!     easifem/base#980
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LUSolve_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/LUSolve_test_2.F90)
!   `sol` or factors of a wrong size
!
! See also: [[LUTSOLVE]]

INTERFACE
  MODULE SUBROUTINE csrMat_LUSOLVE(sol, rhs, alu, jlu, ju, isTranspose)
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! solution `x`, set on output
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side `y`
    REAL(DFP), INTENT(IN) :: alu(:)
    !! values of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: jlu(:)
    !! column indices and row pointers of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: ju(:)
    !! position of the first entry of each row of `U` in `alu`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, solves `(LU)^T x = y`; default `.FALSE.`
  END SUBROUTINE csrMat_LUSOLVE
END INTERFACE

INTERFACE LUSOLVE
  MODULE PROCEDURE csrMat_LUSOLVE
END INTERFACE LUSOLVE

!----------------------------------------------------------------------------
!                                                             LUTSOLVE@ILUT
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Solves the system `(LU)^T x = y` using an incomplete LU factor.
!
! Solves `(LU)^T x = y` for `x`.
! The arrays `alu`, `jlu` and `ju` hold the factors `L` and `U`
! in modified sparse row (MSR) format.
! The ILUT factorization routines create these arrays.
!
! @note
! The size of `rhs` sets the number of unknowns `n`.
! `sol` must have at least `n` entries, and the factors must belong to
! a matrix with `n` rows. Otherwise the routine writes an error message
! and returns without changing `sol`.
! @endnote
!
! Changes:
!   - 2026-12-08: the sizes of `sol` and of the factors are checked,
!     easifem/base#980
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LUTSolve_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/LUTSolve_test_2.F90)
!   `sol` or factors of a wrong size
!
! See also: [[LUSOLVE]]

INTERFACE
  MODULE SUBROUTINE csrMat_LUTSOLVE(sol, rhs, alu, jlu, ju)
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! solution `x`, set on output
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side `y`
    REAL(DFP), INTENT(IN) :: alu(:)
    !! values of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: jlu(:)
    !! column indices and row pointers of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: ju(:)
    !! position of the first entry of each row of `U` in `alu`
  END SUBROUTINE csrMat_LUTSOLVE
END INTERFACE

INTERFACE LUTSOLVE
  MODULE PROCEDURE csrMat_LUTSOLVE
END INTERFACE LUTSOLVE

! !----------------------------------------------------------------------------
! !                                                          LSolve@LinAlg
! !----------------------------------------------------------------------------

! !> author: Vikas Sharma, Ph. D.
! ! date: 14 July 2021
! ! summary: Solve Lx = y by forward elimination technique will be used
! !
! !# Introduction
! ! This subroutine Solve Lx = y by forward elimination technique will be used
! ! Here L is lower triangular matrix with unit diag in CSR format
!
! INTERFACE
! MODULE SUBROUTINE csrMat_LSolve( obj, x, y )
!   TYPE( CSRMatrix_ ), INTENT( IN ) :: obj
!     !! Sparse matrix
!   REAL( DFP ), INTENT( IN ) :: y( : )
!     !! This contains RHS
!   REAL( DFP ), ALLOCATABLE, INTENT( INOUT ) :: x( : )
!     !! This contains solution
! END SUBROUTINE csrMat_LSolve
! END INTERFACE
!
! INTERFACE LSolve
!   MODULE PROCEDURE csrMat_LSolve
! END INTERFACE LSolve
!
! PUBLIC :: LSolve

!----------------------------------------------------------------------------
! !                                                           USolve@LinAlg
! !----------------------------------------------------------------------------

! !> author: Vikas Sharma, Ph. D.
! ! date: 14 July 2021
! ! summary: Solve Ux = y by backward elimination technique will be used
! !
! !# Introduction
! !- This subroutine solve Ux = y by backward elimination technique will be
! ! used
! ! - Here U is upper triangular matrix with unit diag in CSR format

! INTERFACE
! MODULE SUBROUTINE csrMat_USolve( obj, x, y )
!   TYPE( CSRMatrix_ ), INTENT( IN ) :: obj
!     !! Sparse matrix in upper triangle form
!   REAL( DFP ), INTENT( IN ) :: y( : )
!     !! RHS
!   REAL( DFP ), ALLOCATABLE, INTENT( INOUT ) :: x( : )
!     !! Solution
! END SUBROUTINE csrMat_USolve
! END INTERFACE

! INTERFACE USolve
!   MODULE PROCEDURE csrMat_USolve
! END INTERFACE USolve

! PUBLIC :: USolve
END MODULE CSRMatrix_LUSolveMethods

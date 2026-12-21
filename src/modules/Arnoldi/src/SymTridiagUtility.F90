! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! Derived from ARPACK, Copyright (c) 1996-2008 Rice University.
! Developed by D.C. Sorensen, R.B. Lehoucq, C. Yang, and K. Maschhoff.
! See src/modules/Arnoldi/LICENSE for the ARPACK (BSD) license.

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvalues of symmetric tridiagonal matrices

MODULE SymTridiagUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SymTridiagEigen

!----------------------------------------------------------------------------
!                                                            SymTridiagEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvalues and last eigenvector components
!
! Finds all eigenvalues of a symmetric tridiagonal matrix.
! It also finds the last component of each normalized eigenvector.
! The Lanczos method needs only this component for its error bounds.
!
! The method is the implicit QL or QR iteration.
! On success, the eigenvalues are in ascending order.
!
! This is the ARPACK routine `dstqrb` and `sstqrb`.
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/SymTridiagEigen_test_1.F90)

INTERFACE SymTridiagEigen
  MODULE SUBROUTINE SymTridiagEigen1(d, e, z, info)
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: d(:)
    !! on entry, the diagonal of the matrix
    !! on return, the eigenvalues
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: e(:)
    !! on entry, the subdiagonal, in the first `SIZE(d) - 1` entries
    !! on return, destroyed
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: z(:)
    !! on return, the last component of each eigenvector
    !! the size should be at least `SIZE(d)`
    INTEGER(I4B), INTENT(OUT) :: info
    !! 0 on success
    !! if positive, this many entries of `e` did not converge to zero
  END SUBROUTINE SymTridiagEigen1
END INTERFACE SymTridiagEigen

END MODULE SymTridiagUtility

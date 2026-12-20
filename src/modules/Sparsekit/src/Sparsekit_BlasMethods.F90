! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Interfaces of the BLAS routines that the library calls
!
! The code is in the BLAS library. The module `Sparsekit` does not export
! these interfaces.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_BlasMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: daxpy
PUBLIC :: dcopy
PUBLIC :: ddot
PUBLIC :: dnrm2

INTERFACE
  FUNCTION ddot(n, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: dx(*), dy(*)
    REAL(DFP) :: ddot
  END FUNCTION ddot
  FUNCTION dnrm2(n, x, incx)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx
    REAL(DFP), INTENT(IN) :: x(*)
    REAL(DFP) :: dnrm2
  END FUNCTION dnrm2
  SUBROUTINE daxpy(n, da, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: da, dx(*)
    REAL(DFP), INTENT(INOUT) :: dy(*)
  END SUBROUTINE daxpy
  SUBROUTINE dcopy(n, dx, incx, dy, incy)
    IMPORT :: DFP
    IMPORT :: I4B
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n, incx, incy
    REAL(DFP), INTENT(IN) :: dx(*)
    REAL(DFP), INTENT(INOUT) :: dy(*)
  END SUBROUTINE dcopy
END INTERFACE

END MODULE Sparsekit_BlasMethods

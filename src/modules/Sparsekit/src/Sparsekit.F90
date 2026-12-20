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
! summary: All public procedures of the library
!
! This module only exports the public names of the other modules. Use it to
! get all procedures, or use one of the other modules directly.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Divided into one module for each category

MODULE Sparsekit
USE Sparsekit_AlgebraMethods
USE Sparsekit_FormatsMethods
USE Sparsekit_GraphMethods
USE Sparsekit_ILUMethods
USE Sparsekit_IOMethods
USE Sparsekit_IterativeSolverMethods
USE Sparsekit_MatvecMethods
USE Sparsekit_StatisticsMethods
USE Sparsekit_UnaryMethods
IMPLICIT NONE
END MODULE Sparsekit

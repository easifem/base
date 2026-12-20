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

SUBMODULE(CSRMatrix_SparsityMethods) Methods
USE CSRSparsity_Method, ONLY: CSRSetSparsity => SetSparsity
USE ReallocateUtility, ONLY: Reallocate
USE Sparsekit_UnaryMethods, ONLY: CSRSort
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity1
CALL CSRSetSparsity(obj=obj%csr, row=row, col=col)
END PROCEDURE obj_SetSparsity1

!----------------------------------------------------------------------------
!                                                                SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity2
CALL CSRSetSparsity(obj=obj%csr, row=row, col=col)
END PROCEDURE obj_SetSparsity2

!----------------------------------------------------------------------------
!                                                                SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity3
CALL CSRSetSparsity(obj=obj%csr, row=row, col=col, ivar=ivar, jvar=jvar)
END PROCEDURE obj_SetSparsity3

!----------------------------------------------------------------------------
!                                                                SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity4
CALL CSRSetSparsity(obj=obj%csr, row=row, col=col, ivar=ivar, jvar=jvar)
END PROCEDURE obj_SetSparsity4

!----------------------------------------------------------------------------
!                                                                SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity5
LOGICAL(LGT) :: isSameSize

IF (.NOT. obj%csr%isSparsityLock) CALL CSRSetSparsity(obj%csr)

isSameSize = .FALSE.
IF (ALLOCATED(obj%A)) isSameSize = SIZE(obj%A) .EQ. obj%csr%nnz

! Old values belong to the old pattern. If the size changes, they
! cannot be matched to the new entries, so all values are set to zero.
! Reallocate sets the values to zero.
IF (.NOT. isSameSize) CALL Reallocate(obj%A, obj%csr%nnz)
!> Sort entries according to their column index
CALL CSRSort(obj%csr%nrow, obj%A, obj%csr%JA, obj%csr%IA, .TRUE.)

! The pattern stays locked: the first CSRSetSparsity call (or an
! earlier one) locked it, and CSRSort keeps the pattern (easifem/base#1020)
obj%csr%isSorted = .TRUE.
END PROCEDURE obj_SetSparsity5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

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

SUBMODULE(RealVector_AssignMethods) Methods
USE RealVector_ShallowCopyMethods, ONLY: ShallowCopy
USE F95_BLAS, ONLY: COPY
USE RealVector_ConstructorMethods, ONLY: SetTotalDimension, &
                                         Size

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign1
CALL ShallowCopy(Y=lhs, X=rhs)
CALL SetTotalDimension(lhs, rhs%tDimension)
! unallocated rhs%val: lhs is empty
IF (.NOT. ALLOCATED(rhs%val)) RETURN
CALL COPY(Y=lhs%val, X=rhs%val)
END PROCEDURE obj_assign1

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign2
INTEGER(I4B) :: m, ii, aa
CALL ShallowCopy(Y=lhs, X=rhs)
CALL SetTotalDimension(lhs, 1_I4B)
m = 0
DO ii = 1, SIZE(rhs)
  aa = m + 1
  m = m + SIZE(rhs(ii))
  ! empty or unallocated entry: nothing to copy
  IF (m .GE. aa) CALL COPY(Y=lhs%val(aa:m), X=rhs(ii)%val)
END DO
END PROCEDURE obj_assign2

!----------------------------------------------------------------------------
!                                                                     Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign3a
CALL ShallowCopy(Y=lhs, X=rhs)
CALL SetTotalDimension(lhs, 1_I4B)
lhs%val = rhs
END PROCEDURE obj_assign3a

MODULE PROCEDURE obj_assign3b
CALL ShallowCopy(Y=lhs, X=rhs)
CALL SetTotalDimension(lhs, 1_I4B)
lhs%val = rhs
END PROCEDURE obj_assign3b

!----------------------------------------------------------------------------
!                                                                     Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign4a
CALL ShallowCopy(Y=lhs, X=rhs)
! unallocated rhs%val: lhs is empty
IF (.NOT. ALLOCATED(rhs%val)) RETURN
#ifdef USE_Real64
lhs = rhs%val
#else
CALL COPY(Y=lhs, X=rhs%val)
#endif
END PROCEDURE obj_assign4a

MODULE PROCEDURE obj_assign4b
CALL ShallowCopy(Y=lhs, X=rhs)
! unallocated rhs%val: lhs is empty
IF (.NOT. ALLOCATED(rhs%val)) RETURN
#ifdef USE_Real64
CALL COPY(Y=lhs, X=rhs%val)
#else
lhs = rhs%val
#endif
END PROCEDURE obj_assign4b

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign5a
INTEGER(I4B) :: m, ii, aa
CALL ShallowCopy(Y=lhs, X=rhs)
m = 0
DO ii = 1, SIZE(rhs)
  aa = m + 1
  m = m + SIZE(rhs(ii))
  ! empty or unallocated entry: nothing to copy
  IF (m .GE. aa) THEN
#ifndef USE_Real64
    CALL COPY(Y=lhs(aa:m), X=rhs(ii)%val)
#else
    lhs(aa:m) = rhs(ii)%val(:)
#endif
  END IF
END DO
END PROCEDURE obj_assign5a

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign5b
INTEGER(I4B) :: m, ii, aa
CALL ShallowCopy(Y=lhs, X=rhs)
m = 0
DO ii = 1, SIZE(rhs)
  aa = m + 1
  m = m + SIZE(rhs(ii))
  ! empty or unallocated entry: nothing to copy
  IF (m .GE. aa) THEN
#ifdef USE_Real64
    CALL COPY(Y=lhs(aa:m), X=rhs(ii)%val)
#else
    lhs(aa:m) = rhs(ii)%val(:)
#endif
  END IF
END DO
END PROCEDURE obj_assign5b

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign6
lhs = REAL(rhs, DFP)
END PROCEDURE obj_assign6

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign7
IF (ALLOCATED(rhs%val)) THEN
  lhs = INT(rhs%val, I4B)
  RETURN
END IF

! unallocated rhs%val: lhs is empty
IF (ALLOCATED(lhs)) DEALLOCATE (lhs)
ALLOCATE (lhs(0))
END PROCEDURE obj_assign7

!----------------------------------------------------------------------------
!                                                                    Assign
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_assign8
INTEGER(I4B) :: m, ii, aa

m = 0
DO ii = 1, SIZE(rhs)
  m = m + Size(rhs(ii))
END DO

IF (ALLOCATED(lhs)) THEN
  IF (SIZE(lhs) .NE. m .OR. LBOUND(lhs, 1) .NE. 1) DEALLOCATE (lhs)
END IF
IF (.NOT. ALLOCATED(lhs)) ALLOCATE (lhs(m))

m = 0
DO ii = 1, SIZE(rhs)
  aa = m + 1
  m = m + Size(rhs(ii))
  ! empty or unallocated entry: nothing to copy
  IF (m .GE. aa) lhs(aa:m) = INT(rhs(ii)%val, I4B)
END DO
END PROCEDURE obj_assign8

END SUBMODULE Methods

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
! summary: Implementation of the constructor methods

SUBMODULE(SymLanczos_Method) ConstructorMethods
USE InputUtility, ONLY: Input
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
CALL DEALLOCATE (obj)

obj%n = n
obj%nev = nev
obj%which = Input(option=which, default="LM")
obj%ncv = Input(option=ncv, default=MIN(MAX(2 * nev + 1, 20), n))
obj%mode = Input(option=mode, default=1_I4B)
obj%isGeneralized = Input(option=isGeneralized, default=obj%mode .NE. 1)
obj%maxIter = Input(option=maxIter, default=300_I4B)
obj%tol = Input(option=tol, default=0.0_DFP)
IF (obj%tol .LE. 0.0_DFP) obj%tol = 0.5_DFP * EPSILON(1.0_DFP)
obj%isUserShift = Input(option=isUserShift, default=.FALSE.)
obj%isStartVec = PRESENT(startVec)

! If several arguments are wrong, the code is the one that ARPACK gives
IF (n .LE. 0) THEN
  obj%info = -1
ELSE IF (nev .LE. 0) THEN
  obj%info = -2
ELSE IF (obj%ncv .LE. nev .OR. obj%ncv .GT. n) THEN
  obj%info = -3
END IF
IF (obj%maxIter .LE. 0) obj%info = -4
IF (ALL(obj%which .NE. ["LM", "SM", "LA", "SA", "BE"])) obj%info = -5
IF (obj%mode .LT. 1 .OR. obj%mode .GT. 5) THEN
  obj%info = -10
ELSE IF (obj%mode .EQ. 1 .AND. obj%isGeneralized) THEN
  obj%info = -11
ELSE IF (nev .EQ. 1 .AND. obj%which .EQ. "BE") THEN
  obj%info = -13
END IF
IF (obj%isStartVec) THEN
  IF (SIZE(startVec) .NE. n) obj%info = -14
END IF
IF (obj%info .NE. 0) RETURN

ALLOCATE (obj%resid(n), obj%v(n, obj%ncv), obj%workd(n, 3), &
          obj%h(obj%ncv, 2), obj%ritz(obj%ncv), obj%bounds(obj%ncv), &
          obj%shifts(obj%ncv), obj%q(obj%ncv, obj%ncv), &
          obj%ritz0(obj%ncv), obj%bounds0(obj%ncv), source=0.0_DFP)
IF (obj%isStartVec) obj%resid = startVec
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                 DEALLOCATE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
obj = SymLanczos_()
END PROCEDURE obj_Deallocate

END SUBMODULE ConstructorMethods

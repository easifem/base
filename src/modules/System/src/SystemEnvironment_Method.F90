! This module is mainly taken from the source:
! https://github.com/urbanjost/M_system.
! The original name of the program has been changed
! from M_SYSTEM to System_Method.
! This is to confirm to the coding sytles of easifem.
! Original program has been re-organized into module and submodule.
! If you are using easifem for getting methods defined in this
! module, then please use M_System module by using the above link.
! We would like to thank the original author Urban Jost for creating
! This useful module.

!> author: John S. Urban
! date: 2026-02-04
! summary: Read and change the environment variables of the process
!
! This module gives access to the environment variables of the running
! program. It calls C system functions through `ISO_C_BINDING`.
!
! It provides these procedures:
!
! - `System_Getenv` reads a variable.
! - `System_Putenv` and `Set_Environment_Variable` add or change a
!   variable.
! - `System_Unsetenv` deletes a variable.
! - `System_Clearenv` deletes all variables.
! - `System_Readenv` steps through the whole environment table.
!
! A system call can be slower than a normal call, because the operating
! system does the work.
!
! @note
! Always check the error code that a procedure returns.
! @endnote

MODULE SystemEnvironment_Method
USE ISO_C_BINDING, ONLY: C_LONG
IMPLICIT NONE

PRIVATE
PUBLIC :: System_Putenv
PUBLIC :: System_Getenv
PUBLIC :: Set_Environment_Variable
PUBLIC :: System_Unsetenv
PUBLIC :: System_Readenv
PUBLIC :: System_Clearenv

INTEGER(C_LONG), BIND(c, name="longest_env_variable") :: &
  LONGEST_ENV_VARIABLE
!! Length of the longest entry of the environment table.
!! The C side sets it when `System_Initenv` runs, with a minimum of 4096.
!! It is 0 before the first call to `System_Initenv`.
!! `System_Readenv` uses it to size its buffer.

!----------------------------------------------------------------------------
!                                                       System_Putenv@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Add or change an environment variable from a string
!
! Adds or changes an environment variable. The input `string` has the
! form `"NAME=value"`.
!
! If `NAME` is not in the environment, the routine adds it. Otherwise it
! sets the value of `NAME` to `value`.
!
! @note
! Each call allocates a new string that stays alive for the rest of the
! run. Many calls therefore increase the memory use of the program.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/System_Putenv_test_1.F90)
!
! See also: [[Set_Environment_Variable]]

INTERFACE
  MODULE SUBROUTINE System_Putenv(string, err)
    CHARACTER(*), INTENT(IN) :: string
    !! the setting in the form `"NAME=value"`
    INTEGER, OPTIONAL, INTENT(OUT) :: err
    !! error code, 0 on success and nonzero on failure.
    !! A nonzero value usually means the system has too little memory.
  END SUBROUTINE System_Putenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                      System_Getenv@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the value of an environment variable
!
! Returns the value of the environment variable `name`.
!
! The result is blank if `name` is empty, not defined, or has an empty
! value. In that case, if `default` is present, the result is `default`.
!
! Returns:
!   `VALUE` : `CHARACTER(:), ALLOCATABLE` - value of the variable
!
! Examples
!
! - [test 1](|base|System/examples/System_Getenv_test_1.F90)
!
! See also: [[System_Putenv]], [[Set_Environment_Variable]]

INTERFACE
  MODULE FUNCTION System_Getenv(name, default) RESULT(VALUE)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the environment variable
    CHARACTER(*), INTENT(IN), OPTIONAL :: default
    !! value to return when the value would be blank
    CHARACTER(:), ALLOCATABLE :: VALUE
    !! value of the variable, or blank if it is not defined
  END FUNCTION System_Getenv
END INTERFACE

!----------------------------------------------------------------------------
!                                            Set_Environment_Variable@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Add or change an environment variable by name and value
!
! Adds or changes the environment variable `NAME`.
!
! If `NAME` is not in the environment, the routine adds it. Otherwise it
! sets the value of `NAME` to `VALUE`.
!
! Trailing blanks of `NAME` are dropped. `VALUE` is used as given, so
! its trailing blanks stay in the value. Pass `TRIM(VALUE)` to drop
! them.
!
! Examples
!
! - [test 1](|base|System/examples/Set_Environment_Variable_test_1.F90)
! - [test 2](|base|System/examples/Set_Environment_Variable_test_2.F90)
!
! See also: [[System_Putenv]], [[System_Getenv]]

INTERFACE
  MODULE SUBROUTINE Set_Environment_Variable(NAME, VALUE, STATUS)
    CHARACTER(*), INTENT(IN) :: NAME
    !! name of the environment variable
    CHARACTER(*), INTENT(IN) :: VALUE
    !! value to assign to `NAME`
    INTEGER, OPTIONAL, INTENT(OUT) :: STATUS
    !! error code, 0 on success and nonzero on failure.
    !! A nonzero value usually means the system has too little memory.
  END SUBROUTINE Set_Environment_Variable
END INTERFACE

!----------------------------------------------------------------------------
!                                                     System_Clearenv@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Delete all environment variables
!
! Deletes every name-value pair from the environment.
! This helps programs that must start from a known environment.
!
! The routine removes the variables one by one with [[System_Unsetenv]].
! It does not call the C function `clearenv`, which some platforms lack.
!
! The routine stops at the first removal that fails.
! The entries from that one on stay in the environment.
! For example, an entry without `=` cannot be removed.
!
! @warning
! If an error occurs and `ierr` is absent, the routine prints a message
! on `stderr` and stops the program with `ERROR STOP`. If `ierr` is
! present, it prints nothing.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/System_Clearenv_test_1.F90)
! - [test 2](|base|System/examples/System_Clearenv_test_2.F90)
!
! See also: [[System_Unsetenv]]

INTERFACE
  MODULE SUBROUTINE System_Clearenv(ierr)
    INTEGER, INTENT(OUT), OPTIONAL :: ierr
    !! error code, 0 on success and nonzero on failure.
    !! On failure, it holds the code of the failed removal.
  END SUBROUTINE System_Clearenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                     System_Unsetenv@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Delete an environment variable
!
! Deletes the variable `name` from the environment.
!
! If `name` is not in the environment, the call succeeds and nothing
! changes.
!
! @warning
! If an error occurs and `ierr` is absent, the routine prints a message
! on `stderr` and stops the program with `ERROR STOP`. If `ierr` is
! present, it prints nothing.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/System_Unsetenv_test_1.F90)
!
! See also: [[System_Clearenv]]

INTERFACE
  MODULE SUBROUTINE System_Unsetenv(name, ierr)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the variable to delete
    INTEGER, INTENT(OUT), OPTIONAL :: ierr
    !! error code, 0 on success and -1 on failure.
    !! It fails if `name` is empty or contains the character `=`.
  END SUBROUTINE System_Unsetenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                      System_Readenv@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Read the next entry of the environment table
!
! Returns the next entry of the environment table of the process.
! Each call moves one entry forward.
!
! To read the whole table:
!
! 1. Call `System_Initenv` to start at the first entry.
! 2. Call `System_Readenv` repeatedly.
! 3. Stop when it returns a blank string.
!
! After the blank string, the next call starts again at the first entry.
!
! If `System_Initenv` was never called, the first call calls it.
! Then it returns the first entry.
!
! @note
! Reading from several threads at the same time gives undefined results.
! Changing the environment while reading also gives undefined results.
! @endnote
!
! Returns:
!   `string` : `CHARACTER(:), ALLOCATABLE` - the entry
!
! Examples
!
! - [test 1](|base|System/examples/System_Readenv_test_1.F90)
! - [test 2](|base|System/examples/System_Readenv_test_2.F90)
!
! See also: [[System_Clearenv]]

INTERFACE
  MODULE FUNCTION System_Readenv() RESULT(string)
    CHARACTER(:), ALLOCATABLE :: string
    !! the entry in the form `"NAME=VALUE"`, or blank at the end
  END FUNCTION System_Readenv
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemEnvironment_Method

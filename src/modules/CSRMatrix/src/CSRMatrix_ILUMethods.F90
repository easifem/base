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

MODULE CSRMatrix_ILUMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: getILUT
PUBLIC :: getILUTP
PUBLIC :: getILUD
PUBLIC :: getILUDP
PUBLIC :: getILUK

!----------------------------------------------------------------------------
!                                                       getILUT@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUT factorization in MSR format
!
! Builds the ILUT preconditioner of the matrix `obj`. ILUT is an
! incomplete LU factorization with a dual truncation rule.
!
! The rule works on each row of `L` and `U` in two ways.
!
! 1. It drops an entry of `L` whose magnitude is at most `droptol`.
!    For `U`, the limit is `droptol` times the average magnitude of the
!    entries in that row of `obj`.
! 2. It keeps only the `lfil` largest entries of each row of `L`, and
!    the `lfil - 1` largest off-diagonal entries of each row of `U`.
!
! Use `droptol = 0` to keep only the largest entries. Use `lfil`
! equal to the number of rows to get a plain threshold method. Then the
! amount of fill-in is hard to predict.
!
! The factors come back in Modified Sparse Row (MSR) format, in `ALU` and
! `JLU`. The routine allocates both arrays. `ALU(1:n)` holds the inverse
! of the diagonal of `U`, where `n` is the number of rows. Row `i` holds
! the strictly lower part of row `i` of `L` first, then the upper part of
! row `i` of `U`. The unit diagonal of `L` is not stored. `JU(i)` gives
! the position in `ALU` where row `i` of `U` starts.
!
! The size of `ALU` and `JLU` is `2 * (lfil + 1) * n`. The factors fill
! only the first `JLU(n + 1) - 1` entries.
!
! @note
! A zero pivot does not stop the routine. It replaces the pivot by a
! small multiple of the average magnitude of the row.
! @endnote
!
! @warning
! The memory grows with `lfil * n`. A large `lfil`, such as `lfil = n`,
! needs memory of order `n**2`.
! @endwarning
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUT_test_1.F90)
!
! See also: [[csrMat_getILUT2]], [[csrMat_getILUTP1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUT1(obj, ALU, JLU, JU, lfil, droptol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ALU(:)
    !! values of the `L` and `U` factors in MSR format
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JLU(:)
    !! index array of the MSR format, same size as `ALU`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JU(:)
    !! start of each row of `U` in `ALU`, size `n`
    INTEGER(I4B), INTENT(IN) :: lfil
    !! fill-in limit per row of `L` and of `U`, `lfil >= 0`
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
  END SUBROUTINE csrMat_getILUT1
END INTERFACE

INTERFACE getILUT
  MODULE PROCEDURE csrMat_getILUT1
END INTERFACE getILUT

!----------------------------------------------------------------------------
!                                                       getILUT@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUT factorization as a `CSRMatrix_`
!
! Builds the ILUT preconditioner of the matrix `obj`. ILUT is an
! incomplete LU factorization with a dual truncation rule.
!
! This routine gives the same factors as [[csrMat_getILUT1]]. It returns
! them as a `CSRMatrix_` instead of MSR arrays.
!
! `Pmat` holds `L` without its unit diagonal, together with `U` and its
! diagonal. `Pmat` holds the diagonal of `U` itself, not its inverse.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUT_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUT_test_2.F90)
!
! Changes:
!   - 2026-12-12: A large pivot keeps its value in `Pmat`. Before, the
!     check `.APPROXEQ. 0` took its tiny inverse for zero (easifem/base#594).
!
! See also: [[csrMat_getILUT1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUT2(obj, Pmat, lfil, droptol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    TYPE(CSRMatrix_), INTENT(INOUT) :: Pmat
    !! the `L` and `U` factors
    INTEGER(I4B), INTENT(IN) :: lfil
    !! fill-in limit per row of `L` and of `U`, `lfil >= 0`
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
  END SUBROUTINE csrMat_getILUT2
END INTERFACE

INTERFACE getILUT
  MODULE PROCEDURE csrMat_getILUT2
END INTERFACE getILUT

!----------------------------------------------------------------------------
!                                                      getILUTP@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUTP factorization in MSR format
!
! Builds the ILUTP preconditioner of the matrix `obj`. ILUTP is ILUT with
! column pivoting. It is an incomplete LU factorization with a dual
! truncation rule.
!
! The rule works on each row of `L` and `U` in two ways.
!
! 1. It drops an entry of `L` whose magnitude is at most `droptol`.
!    For `U`, the limit is `droptol` times the average magnitude of the
!    entries in that row of `obj`.
! 2. It keeps only the `lfil` largest entries of each row of `L`, and
!    the `lfil - 1` largest off-diagonal entries of each row of `U`.
!
! The routine may swap columns during the factorization. At step `i`,
! it swaps columns `i` and `j` when `abs(a(i,j)) * permtol` exceeds
! `abs(a(i,i))`. Use `permtol = 0` to never swap. Values from `0.01`
! to `0.1` work well. Set `mbloc` to the number of rows to allow swaps in the
! whole matrix. A smaller `mbloc` allows swaps only inside diagonal
! blocks of that size. This helps in PDE problems with several unknowns
! per node.
!
! `IPERM(1:n)` holds the old number of each unknown. `IPERM(n+1:2*n)`
! holds the new number of each unknown.
!
! The factors come back in Modified Sparse Row (MSR) format, in `ALU` and
! `JLU`. The routine allocates both arrays with size `nnz + n + 1`,
! where `nnz` is the number of nonzeros of `obj`. If the factors do not
! fit, the routine doubles the size and tries again, at most 30 times.
! `ALU(1:n)` holds the inverse of the diagonal of `U`,
! where `n` is the number of rows. Row `i` holds the strictly lower part
! of row `i` of `L` first, then the upper part of row `i` of `U`. The
! unit diagonal of `L` is not stored. `JU(i)` gives the position in `ALU`
! where row `i` of `U` starts.
!
! @note
! The factors are those of `A P`, where `P` permutes the columns:
! column `j` of `A P` is column `IPERM(j)` of `A`. The column indices
! of the factors use the new numbering. If `y` solves `L U y = b`, then
! `x(IPERM(j)) = y(j)` solves `A x = b`.
! @endnote
!
! The routine does not change `obj`. The column swaps act on a copy of
! its column indices.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix. Too small
! an array after 30 tries is also an error.
! @endnote
!
! Changes:
!   - 2026-12-08: The first size of `ALU` and `JLU` is `nnz + n + 1`,
!     and the size doubles on each retry. Small matrices no longer hang.
!   - 2026-12-08: `obj` is `INTENT(IN)`. Before, the column indices of
!     `obj` came back in the new numbering (easifem/base#976).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUTP_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUTP_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/getILUTP_test_3.F90)
!
! See also: [[csrMat_getILUTP2]], [[csrMat_getILUT1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUTP1(obj, ALU, JLU, JU, lfil, droptol, &
    & permtol, mbloc, IPERM)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format, not changed
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ALU(:)
    !! values of the `L` and `U` factors in MSR format
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JLU(:)
    !! index array of the MSR format, same size as `ALU`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JU(:)
    !! start of each row of `U` in `ALU`, size `n`
    INTEGER(I4B), INTENT(IN) :: lfil
    !! fill-in limit per row of `L` and of `U`, `lfil >= 0`
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! tolerance ratio for column swaps, 0 means never swap
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks that limit the column swaps
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IPERM(:)
    !! permutation arrays, size `2 * n`
  END SUBROUTINE csrMat_getILUTP1
END INTERFACE

INTERFACE getILUTP
  MODULE PROCEDURE csrMat_getILUTP1
END INTERFACE getILUTP

!----------------------------------------------------------------------------
!                                                      getILUTP@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUTP factorization as a `CSRMatrix_`
!
! Builds the ILUTP preconditioner of the matrix `obj`. ILUTP is ILUT with
! column pivoting.
!
! This routine gives the same factors as [[csrMat_getILUTP1]]. It returns
! them as a `CSRMatrix_` instead of MSR arrays. See that routine for the
! meaning of `permtol`, `mbloc` and `IPERM`.
!
! `Pmat` holds `L` without its unit diagonal, together with `U` and its
! diagonal. `Pmat` holds the diagonal of `U` itself, not its inverse.
!
! @note
! The column indices of `Pmat` use the new numbering given by `IPERM`,
! as in [[csrMat_getILUTP1]].
! @endnote
!
! The routine does not change `obj`.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix.
! @endnote
!
! Changes:
!   - 2026-12-08: `obj` is `INTENT(IN)`. Before, the column indices of
!     `obj` came back in the new numbering (easifem/base#976).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUTP_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUTP_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/getILUTP_test_3.F90)
!
! Changes:
!   - 2026-12-12: A large pivot keeps its value in `Pmat`. Before, the
!     check `.APPROXEQ. 0` took its tiny inverse for zero (easifem/base#594).
!
! See also: [[csrMat_getILUTP1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUTP2(obj, Pmat, lfil, droptol, permtol, &
    & mbloc, IPERM)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format, not changed
    TYPE(CSRMatrix_), INTENT(INOUT) :: Pmat
    !! the `L` and `U` factors
    INTEGER(I4B), INTENT(IN) :: lfil
    !! fill-in limit per row of `L` and of `U`, `lfil >= 0`
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! tolerance ratio for column swaps, 0 means never swap
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks that limit the column swaps
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IPERM(:)
    !! permutation arrays, size `2 * n`
  END SUBROUTINE csrMat_getILUTP2
END INTERFACE

INTERFACE getILUTP
  MODULE PROCEDURE csrMat_getILUTP2
END INTERFACE getILUTP

!----------------------------------------------------------------------------
!                                                        getILUD@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUD factorization in MSR format
!
! Builds the ILUD preconditioner of the matrix `obj`. ILUD is an
! incomplete LU factorization with threshold dropping.
!
! The routine drops an entry of `L` whose magnitude is at most
! `droptol`. For `U`, the limit is `droptol` times the magnitude of the
! diagonal entry of `U` in that row. Unlike ILUT, there is no limit on
! the number of entries per row.
!
! The parameter `alpha` sets the diagonal compensation. For each row,
! the routine sums the dropped entries. It adds `alpha` times this sum
! to the diagonal entry of `U`. With `alpha = 0` the method is ILU with
! threshold. With `alpha = 1` it is MILU with threshold.
!
! The factors come back in Modified Sparse Row (MSR) format, in `ALU` and
! `JLU`. The routine allocates both arrays with size `nnz + n + 1`,
! where `nnz` is the number of nonzeros of `obj`. If the factors do not
! fit, the routine doubles the size and tries again, at most 30 times.
! `ALU(1:n)` holds the
! inverse of the diagonal of `U`, where `n` is the number of rows. Row
! `i` holds the strictly lower part of row `i` of `L` first, then the
! upper part of row `i` of `U`. The unit diagonal of `L` is not stored.
! `JU(i)` gives the position in `ALU` where row `i` of `U` starts.
!
! @note
! A zero pivot does not stop the routine. It replaces the pivot by a
! small multiple of the average magnitude of the row.
! @endnote
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row and a wrong input matrix. Too small an array after 30
! tries is also an error.
! @endnote
!
! Changes:
!   - 2026-12-08: The first size of `ALU` and `JLU` is `nnz + n + 1`,
!     and the size doubles on each retry, at most 30 times. Small
!     matrices no longer fail.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUD_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUD_test_2.F90)
!
! See also: [[csrMat_getILUD2]], [[csrMat_getILUDP1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUD1(obj, ALU, JLU, JU, alpha, droptol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ALU(:)
    !! values of the `L` and `U` factors in MSR format
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JLU(:)
    !! index array of the MSR format, same size as `ALU`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JU(:)
    !! start of each row of `U` in `ALU`, size `n`
    REAL(DFP), INTENT(IN) :: alpha
    !! diagonal compensation parameter, 0 for ILU, 1 for MILU
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
  END SUBROUTINE csrMat_getILUD1
END INTERFACE

INTERFACE getILUD
  MODULE PROCEDURE csrMat_getILUD1
END INTERFACE getILUD

!----------------------------------------------------------------------------
!                                                       getILUD@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUD factorization as a `CSRMatrix_`
!
! Builds the ILUD preconditioner of the matrix `obj`. ILUD is an
! incomplete LU factorization with threshold dropping.
!
! This routine gives the same factors as [[csrMat_getILUD1]]. It returns
! them as a `CSRMatrix_` instead of MSR arrays. See that routine for the
! meaning of `alpha` and `droptol`.
!
! `Pmat` holds `L` without its unit diagonal, together with `U` and its
! diagonal. `Pmat` holds the diagonal of `U` itself, not its inverse.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row and a wrong input matrix. Too small an array after 30
! tries is also an error.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUD_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUD_test_2.F90)
!
! Changes:
!   - 2026-12-12: A large pivot keeps its value in `Pmat`. Before, the
!     check `.APPROXEQ. 0` took its tiny inverse for zero (easifem/base#594).
!
! See also: [[csrMat_getILUD1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUD2(obj, Pmat, alpha, droptol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    TYPE(CSRMatrix_), INTENT(INOUT) :: Pmat
    !! the `L` and `U` factors
    REAL(DFP), INTENT(IN) :: alpha
    !! diagonal compensation parameter, 0 for ILU, 1 for MILU
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
  END SUBROUTINE csrMat_getILUD2
END INTERFACE

INTERFACE getILUD
  MODULE PROCEDURE csrMat_getILUD2
END INTERFACE getILUD

!----------------------------------------------------------------------------
!                                                       getILUDP@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUDP factorization in MSR format
!
! Builds the ILUDP preconditioner of the matrix `obj`. ILUDP is ILUD
! with column pivoting. It is an incomplete LU factorization with
! threshold dropping.
!
! The routine drops an entry `a(i,j)` of row `i` if its magnitude is
! below `droptol` times the weighted norm of that row. The weighted
! norm is the 1-norm of the row divided by its number of nonzeros.
!
! The parameter `alpha` sets the diagonal compensation. For each row,
! the routine sums the dropped entries. It adds `alpha` times this sum
! to the diagonal entry of `U`. With `alpha = 0` the method is ILU with
! threshold. With `alpha = 1` it is MILU with threshold.
!
! The routine may swap columns during the factorization. At step `i`,
! it swaps columns `i` and `j` when `abs(a(i,j)) * permtol` exceeds
! `abs(a(i,i))`. Use `permtol = 0` to never swap. Values from `0.01`
! to `0.1` work well. Set `mbloc` to the number of rows to allow swaps in the
! whole matrix. A smaller `mbloc` allows swaps only inside diagonal
! blocks of that size. This helps in PDE problems with several unknowns
! per node.
!
! `IPERM(1:n)` holds the old number of each unknown. `IPERM(n+1:2*n)`
! holds the new number of each unknown.
!
! The factors come back in Modified Sparse Row (MSR) format, in `ALU` and
! `JLU`. The routine allocates both arrays with size `nnz + n + 1`,
! where `nnz` is the number of nonzeros of `obj`. If the factors do not
! fit, the routine doubles the size and tries again, at most 30 times.
! `ALU(1:n)` holds the inverse of the diagonal of `U`,
! where `n` is the number of rows. Row `i` holds the strictly lower part
! of row `i` of `L` first, then the upper part of row `i` of `U`. The
! unit diagonal of `L` is not stored. `JU(i)` gives the position in `ALU`
! where row `i` of `U` starts.
!
! @note
! The factors are those of `A P`, where `P` permutes the columns:
! column `j` of `A P` is column `IPERM(j)` of `A`. The column indices
! of the factors use the new numbering. If `y` solves `L U y = b`, then
! `x(IPERM(j)) = y(j)` solves `A x = b`.
! @endnote
!
! The routine does not change `obj`. The column swaps act on a copy of
! its column indices.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row and a wrong input matrix. Too small an array after 30
! tries is also an error.
! @endnote
!
! Changes:
!   - 2026-12-08: The first size of `ALU` and `JLU` is `nnz + n + 1`,
!     and the size doubles on each retry. Small matrices no longer
!     hang. A zero row stops the routine instead of a retry.
!   - 2026-12-08: `obj` is `INTENT(IN)`. Before, the column indices of
!     `obj` came back in the new numbering (easifem/base#976).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUDP_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUDP_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/getILUDP_test_3.F90)
!
! See also: [[csrMat_getILUDP2]], [[csrMat_getILUD1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUDP1(obj, ALU, JLU, JU, alpha, droptol, &
    & permtol, mbloc, IPERM)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format, not changed
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ALU(:)
    !! values of the `L` and `U` factors in MSR format
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JLU(:)
    !! index array of the MSR format, same size as `ALU`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JU(:)
    !! start of each row of `U` in `ALU`, size `n`
    REAL(DFP), INTENT(IN) :: alpha
    !! diagonal compensation parameter, 0 for ILU, 1 for MILU
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! tolerance ratio for column swaps, 0 means never swap
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks that limit the column swaps
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IPERM(:)
    !! permutation arrays, size `2 * n`
  END SUBROUTINE csrMat_getILUDP1
END INTERFACE

INTERFACE getILUDP
  MODULE PROCEDURE csrMat_getILUDP1
END INTERFACE getILUDP

!----------------------------------------------------------------------------
!                                                      getILUDP@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILUDP factorization as a `CSRMatrix_`
!
! Builds the ILUDP preconditioner of the matrix `obj`. ILUDP is ILUD
! with column pivoting.
!
! This routine gives the same factors as [[csrMat_getILUDP1]]. It returns
! them as a `CSRMatrix_` instead of MSR arrays. See that routine for the
! meaning of `alpha`, `droptol`, `permtol`, `mbloc` and `IPERM`.
!
! `Pmat` holds `L` without its unit diagonal, together with `U` and its
! diagonal. `Pmat` holds the diagonal of `U` itself, not its inverse.
!
! @note
! The column indices of `Pmat` use the new numbering given by `IPERM`,
! as in [[csrMat_getILUDP1]].
! @endnote
!
! The routine does not change `obj`.
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row and a wrong input matrix.
! @endnote
!
! Changes:
!   - 2026-12-08: `obj` is `INTENT(IN)`. Before, the column indices of
!     `obj` came back in the new numbering (easifem/base#976).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUDP_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUDP_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/getILUDP_test_3.F90)
!
! Changes:
!   - 2026-12-12: A large pivot keeps its value in `Pmat`. Before, the
!     check `.APPROXEQ. 0` took its tiny inverse for zero (easifem/base#594).
!
! See also: [[csrMat_getILUDP1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUDP2(obj, Pmat, alpha, droptol, &
    & permtol, mbloc, IPERM)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format, not changed
    TYPE(CSRMatrix_), INTENT(INOUT) :: Pmat
    !! the `L` and `U` factors
    REAL(DFP), INTENT(IN) :: alpha
    !! diagonal compensation parameter, 0 for ILU, 1 for MILU
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! tolerance ratio for column swaps, 0 means never swap
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks that limit the column swaps
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IPERM(:)
    !! permutation arrays, size `2 * n`
  END SUBROUTINE csrMat_getILUDP2
END INTERFACE

INTERFACE getILUDP
  MODULE PROCEDURE csrMat_getILUDP2
END INTERFACE getILUDP

!----------------------------------------------------------------------------
!                                                       getILUK@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILU(k) factorization in MSR format
!
! Builds the ILU(k) preconditioner of the matrix `obj`. ILU(k) is an
! incomplete LU factorization with level of fill-in `k`.
!
! The routine drops every entry whose level of fill is larger than
! `lfil` during the factorization. Entries of the original matrix have
! level 0.
!
! The factors come back in Modified Sparse Row (MSR) format, in `ALU` and
! `JLU`. The routine allocates both arrays with size `nnz + n + 1`,
! where `nnz` is the number of nonzeros of `obj`. If the factors do not
! fit, the routine doubles the size and tries again, at most 30 times.
! `ALU(1:n)` holds the inverse of the diagonal of `U`,
! where `n` is the number of rows. Row `i` holds the strictly lower part
! of row `i` of `L` first, then the upper part of row `i` of `U`. The
! unit diagonal of `L` is not stored. `JU(i)` gives the position in `ALU`
! where row `i` of `U` starts.
!
! `LEVS` has the same size as `ALU`. `LEVS(k)` is the level of fill of
! the entry `ALU(k)` of `U`, for `k` from `JU(i)` to `JLU(i + 1) - 1`.
! The routine does not set `LEVS` at the positions of `L`.
!
! @note
! The levels of fill are for information only. An LU solve does not
! need them.
! @endnote
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix. Too small
! an array after 30 tries is also an error.
! @endnote
!
! Changes:
!   - 2026-12-08: The first size of `ALU` and `JLU` is `nnz + n + 1`,
!     and the size doubles on each retry. Small matrices no longer hang
!     or write past the end of `JLU`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUK_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUK_test_2.F90)
!
! See also: [[csrMat_getILUK2]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUK1(obj, ALU, JLU, JU, lfil, LEVS)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ALU(:)
    !! values of the `L` and `U` factors in MSR format
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JLU(:)
    !! index array of the MSR format, same size as `ALU`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: JU(:)
    !! start of each row of `U` in `ALU`, size `n`
    INTEGER(I4B), INTENT(IN) :: lfil
    !! largest level of fill to keep, `lfil >= 0`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: LEVS(:)
    !! level of fill of each entry of `U` in `ALU`, same size as `ALU`
  END SUBROUTINE csrMat_getILUK1
END INTERFACE

INTERFACE getILUK
  MODULE PROCEDURE csrMat_getILUK1
END INTERFACE getILUK

!----------------------------------------------------------------------------
!                                                       getILUK@ILUTMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Computes the ILU(k) factorization as a `CSRMatrix_`
!
! Builds the ILU(k) preconditioner of the matrix `obj`. ILU(k) is an
! incomplete LU factorization with level of fill-in `k`.
!
! This routine gives the same factors as [[csrMat_getILUK1]]. It returns
! them as a `CSRMatrix_` instead of MSR arrays.
!
! `Pmat` holds `L` without its unit diagonal, together with `U` and its
! diagonal. `Pmat` holds the diagonal of `U` itself, not its inverse.
!
! `LEVS` returns the levels of fill of `U` in the MSR form of the
! factors, as in [[csrMat_getILUK1]]. Its size can be larger than the
! number of entries of `Pmat`.
!
! @note
! The levels of fill are for information only. An LU solve does not
! need them.
! @endnote
!
! @note
! On any error the routine prints a message and stops the program. Errors
! are a zero row, an invalid `lfil` and a wrong input matrix.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/getILUK_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/getILUK_test_2.F90)
!
! Changes:
!   - 2026-12-12: A large pivot keeps its value in `Pmat`. Before, the
!     check `.APPROXEQ. 0` took its tiny inverse for zero (easifem/base#594).
!
! See also: [[csrMat_getILUK1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getILUK2(obj, Pmat, lfil, LEVS)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    TYPE(CSRMatrix_), INTENT(INOUT) :: Pmat
    !! the `L` and `U` factors
    INTEGER(I4B), INTENT(IN) :: lfil
    !! largest level of fill to keep, `lfil >= 0`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: LEVS(:)
    !! level of fill of each entry of the factors
  END SUBROUTINE csrMat_getILUK2
END INTERFACE

INTERFACE getILUK
  MODULE PROCEDURE csrMat_getILUK2
END INTERFACE getILUK

END MODULE CSRMatrix_ILUMethods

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

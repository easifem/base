# This program is a part of EASIFEM library
# Expandable And Scalable Infrastructure for Finite Element Methods
# htttps://www.easifem.com
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https: //www.gnu.org/licenses/>

set(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
target_sources(
  ${PROJECT_NAME}
  PRIVATE ${src_path}/RitzSortUtility@Methods.F90
          ${src_path}/SymTridiagUtility@Methods.F90
          ${src_path}/ArnoldiBase_Method@Methods.F90
          ${src_path}/SymLanczos_Method@ConstructorMethods.F90
          ${src_path}/SymLanczos_Method@ShiftMethods.F90
          ${src_path}/SymLanczos_Method@IterateMethods.F90
          ${src_path}/SymLanczos_Method@EigenMethods.F90
          ${src_path}/Arnoldi_Method@ConstructorMethods.F90
          ${src_path}/Arnoldi_Method@ShiftMethods.F90
          ${src_path}/Arnoldi_Method@IterateMethods.F90
          ${src_path}/Arnoldi_Method@EigenMethods.F90
          ${src_path}/ComplexArnoldi_Method@ConstructorMethods.F90
          ${src_path}/ComplexArnoldi_Method@ShiftMethods.F90
          ${src_path}/ComplexArnoldi_Method@IterateMethods.F90
          ${src_path}/ComplexArnoldi_Method@EigenMethods.F90
          ${src_path}/ArnoldiSolve_Method@Methods.F90)

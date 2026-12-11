! This file is part of mctc-lib.
!
! Licensed under the Apache License, Version 2.0 (the "License");
! you may not use this file except in compliance with the License.
! You may obtain a copy of the License at
!
!     http://www.apache.org/licenses/LICENSE-2.0
!
! Unless required by applicable law or agreed to in writing, software
! distributed under the License is distributed on an "AS IS" BASIS,
! WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
! See the License for the specific language governing permissions and
! limitations under the License.

module test_write_pymatgen
   use mctc_env_accuracy, only : wp
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, check
   use mctc_io_math, only : matdet_3x3
   use mctc_io_read_pymatgen, only : read_pymatgen
   use mctc_io_structure, only : structure_type
   use mctc_io_write_pymatgen, only : write_pymatgen
   use mctc_version, only : get_mctc_feature
   use testsuite_structure, only : get_structure
   implicit none
   private

   public :: collect_write_pymatgen

   real(wp), parameter :: thr = 100 * epsilon(1.0_wp)


contains


!> Collect all exported unit tests
subroutine collect_write_pymatgen(testsuite)

   !> Collection of tests
   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   logical :: with_json

   with_json = get_mctc_feature("json")

   testsuite = [ &
      & new_unittest("valid1-pymatgen", test_valid1_pymatgen, should_fail=.not.with_json), &
      & new_unittest("valid2-pymatgen", test_valid2_pymatgen, should_fail=.not.with_json), &
      & new_unittest("valid3-pymatgen", test_valid3_pymatgen, should_fail=.not.with_json) &
      & ]

end subroutine collect_write_pymatgen


subroutine test_valid1_pymatgen(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit, nat, nid

   call get_structure(struc, "mindless01")
   struc%charge = 0.5_wp
   nat = struc%nat
   nid = struc%nid

   open(status="scratch", newunit=unit)
   call write_pymatgen(struc, unit)
   rewind(unit)

   call read_pymatgen(struc, unit, error)
   close(unit)
   if (allocated(error)) return

   call check(error, struc%charge, 0.5_wp, "Fractional charge not preserved", thr=thr)
   if (allocated(error)) return
   call check(error, struc%nat, nat, "Number of atoms does not match")
   if (allocated(error)) return
   call check(error, struc%nid, nid, "Number of species does not match")
   if (allocated(error)) return

end subroutine test_valid1_pymatgen


subroutine test_valid2_pymatgen(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit, nat, nid

   call get_structure(struc, "x01")
   nat = struc%nat
   nid = struc%nid

   open(status="scratch", newunit=unit)
   call write_pymatgen(struc, unit)
   rewind(unit)

   call read_pymatgen(struc, unit, error)
   close(unit)
   if (allocated(error)) return

   call check(error, struc%nat, nat, "Number of atoms does not match")
   if (allocated(error)) return
   call check(error, struc%nid, nid, "Number of species does not match")
   if (allocated(error)) return
   call check(error, allocated(struc%lattice), .true., "Lattice not allocated")
   if (allocated(error)) return

end subroutine test_valid2_pymatgen


subroutine test_valid3_pymatgen(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit
   real(wp) :: chirality

   call get_structure(struc, "chiral")
   chirality = matdet_3x3(struc%xyz(:, 2:4) - spread(struc%xyz(:, 1), 2, 3))

   open(status="scratch", newunit=unit)
   call write_pymatgen(struc, unit)
   rewind(unit)

   call read_pymatgen(struc, unit, error)
   close(unit)
   if (allocated(error)) return

   call check(error, matdet_3x3(struc%xyz(:, 2:4) - spread(struc%xyz(:, 1), 2, 3)), &
      & chirality, thr=1.0e-8_wp, message="Handedness of the structure is not preserved")
   if (allocated(error)) return

end subroutine test_valid3_pymatgen


end module test_write_pymatgen

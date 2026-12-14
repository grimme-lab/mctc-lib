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

module test_write_pdb
   use, intrinsic :: ieee_arithmetic, only : ieee_quiet_nan, ieee_value
   use mctc_env_accuracy, only : wp
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, check
   use mctc_io, only : filetype, write_structure
   use mctc_io_read_pdb, only : read_pdb
   use mctc_io_structure, only : structure_type, new
   use mctc_io_structure_info, only : pdb_data
   use mctc_io_write_pdb, only : write_pdb
   use testsuite_structure, only : get_structure
   implicit none
   private

   public :: collect_write_pdb


contains


!> Collect all exported unit tests
subroutine collect_write_pdb(testsuite)

   !> Collection of tests
   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   testsuite = [ &
      & new_unittest("valid1-pdb", test_valid1_pdb), &
      & new_unittest("valid2-pdb", test_valid2_pdb), &
      & new_unittest("missing-location", test_missing_location), &
      & new_unittest("duplicate-location", test_duplicate_location), &
      & new_unittest("invalid1-pdb", test_invalid1_pdb, should_fail=.true.), &
      & new_unittest("invalid2-pdb", test_invalid2_pdb, should_fail=.true.), &
      & new_unittest("invalid3-pdb", test_invalid3_pdb, should_fail=.true.) &
      & ]

end subroutine collect_write_pdb


subroutine test_valid1_pdb(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit, nat, nid

   call get_structure(struc, "mindless01")
   nat = struc%nat
   nid = struc%nid

   open(status="scratch", newunit=unit)
   call write_pdb(struc, unit)
   rewind(unit)

   call read_pdb(struc, unit, error)
   close(unit)
   if (allocated(error)) return

   call check(error, struc%nat, nat, "Number of atoms does not match")
   if (allocated(error)) return
   call check(error, struc%nid, nid, "Number of species does not match")
   if (allocated(error)) return

end subroutine test_valid1_pdb


subroutine test_valid2_pdb(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit
   real(wp) :: xyz(3, 4)
   character(len=120) :: line

   xyz = 0.0_wp
   xyz(1, :) = [0.0_wp, 1.0_wp, 2.0_wp, 3.0_wp]
   call new(struc, ["N", "C", "C", "O"], xyz)
   allocate(struc%pdb(struc%nat))

   ! Legacy positional constructors should still default to full occupancy.
   struc%pdb(1) = pdb_data(.false., 0, 1, " N  ", " ", "SER", "A", " ", "SEG1")
   struc%pdb(2) = pdb_data(.false., 0, 1, " CA ", "A", "SER", "A", " ", &
      & "SEG1", occupancy=0.60_wp)
   struc%pdb(3) = pdb_data(.true., 0, 1, " CA ", "B", "SEP", "A", " ", &
      & "SEG1", occupancy=0.40_wp)
   struc%pdb(4) = pdb_data(.true., 0, 2, " O  ", " ", "HOH", "B", " ", "SEG2")

   open(status="scratch", newunit=unit)
   call write_pdb(struc, unit, error=error)
   if (allocated(error)) return

   rewind(unit)

   read(unit, "(a)") line
   call check(error, line(55:60), "  1.00", "Incorrect default occupancy")
   if (allocated(error)) return

   read(unit, "(a)") line
   call check(error, line(17:17), "A", "Alternative location indicator was not written")
   if (allocated(error)) return

   call check(error, line(55:60), "  0.60", "Incorrect occupancy for A")
   if (allocated(error)) return

   read(unit, "(a)") line
   call check(error, line(1:6), "HETATM", "Unexpected TER between alternatives")
   if (allocated(error)) return

   call check(error, line(17:17), "B", "Alternative location indicator was not written")
   if (allocated(error)) return

   call check(error, line(55:60), "  0.40", "Incorrect occupancy for B")
   if (allocated(error)) return

   read(unit, "(a)") line
   call check(error, line(1:3), "TER", "Missing terminator at chain boundary")
   if (allocated(error)) return

   call check(error, line(18:26), "SEP A   1", "Incorrect terminating residue")
   if (allocated(error)) return

   rewind(unit)
   call read_pdb(struc, unit, error)
   close(unit)
   if (allocated(error)) return

   call check(error, struc%nat, 3, "Incorrect atom count after round trip")
   if (allocated(error)) return

   call check(error, struc%pdb(2)%occupancy, 0.60_wp, "Lost partial occupancy")
   if (allocated(error)) return

   call check(error, struc%pdb(2)%segid, "SEG1", "Lost segment identifier")

end subroutine test_valid2_pdb


subroutine test_missing_location(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   call check_invalid_site(error, " ", "requires alternate location")

end subroutine test_missing_location


subroutine test_duplicate_location(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   call check_invalid_site(error, "A", "duplicate alternate location")

end subroutine test_duplicate_location


subroutine check_invalid_site(error, loc, message)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Location identifier on the second copy of the site
   character(len=1), intent(in) :: loc

   !> Expected diagnostic
   character(len=*), intent(in) :: message

   type(structure_type) :: struc
   type(error_type), allocatable :: write_error
   integer :: unit, stat
   real(wp) :: xyz(3, 3)
   character(len=80) :: line

   xyz = 0.0_wp
   call new(struc, ["C", "C", "C"], xyz)
   allocate(struc%pdb(struc%nat))
   struc%pdb%name = " CA "
   struc%pdb%residue = "SER"
   struc%pdb%chains = "A"
   struc%pdb%residue_number = [1, 2, 1]
   struc%pdb%occupancy = [0.50_wp, 1.00_wp, 0.50_wp]
   struc%pdb%loc = ["A", " ", loc]

   open(status="scratch", newunit=unit)
   call write_structure(struc, unit, filetype%pdb, write_error)
   rewind(unit)
   read(unit, "(a)", iostat=stat) line
   close(unit)

   call check(error, allocated(write_error), "Invalid site accepted")
   if (allocated(error)) return

   call check(error, index(write_error%message, message) > 0, &
      & "Unexpected diagnostic for invalid site", write_error%message)
   if (allocated(error)) return

   call check(error, is_iostat_end(stat), "Wrote part of an invalid model")

end subroutine check_invalid_site


subroutine test_invalid1_pdb(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit
   real(wp) :: xyz(3, 1)

   xyz(:, 1) = [0.0_wp, 0.0_wp, 0.0_wp]

   call new(struc, [character(len=2) :: "C "], xyz)
   allocate(struc%pdb(struc%nat))

   struc%pdb(1)%name = " C  "
   struc%pdb(1)%residue = "SER"
   struc%pdb(1)%chains = "A"
   struc%pdb(1)%residue_number = 1
   struc%pdb(1)%occupancy = 1.50_wp

   open(status="scratch", newunit=unit)
   call write_pdb(struc, unit, error=error)
   close(unit)

end subroutine test_invalid1_pdb


subroutine test_invalid2_pdb(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit
   real(wp) :: xyz(3, 1)

   xyz(:, 1) = [0.0_wp, 0.0_wp, 0.0_wp]

   call new(struc, [character(len=2) :: "N "], xyz)
   allocate(struc%pdb(struc%nat))

   struc%pdb(1)%residue = "SER"
   struc%pdb(1)%chains = "A"
   struc%pdb(1)%residue_number = 1
   struc%pdb(1)%occupancy = -0.10_wp

   open(status="scratch", newunit=unit)
   call write_pdb(struc, unit, error=error)
   close(unit)

end subroutine test_invalid2_pdb


subroutine test_invalid3_pdb(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: struc
   integer :: unit
   real(wp) :: xyz(3, 1)

   xyz(:, 1) = [0.0_wp, 0.0_wp, 0.0_wp]

   call new(struc, [character(len=2) :: "O "], xyz)
   allocate(struc%pdb(struc%nat))

   struc%pdb(1)%residue = "HOH"
   struc%pdb(1)%chains = "A"
   struc%pdb(1)%residue_number = 1
   ! NaN value for the occupancy, which is unphysical
   struc%pdb(1)%occupancy = ieee_value(0.0_wp, ieee_quiet_nan)

   open(status="scratch", newunit=unit)
   call write_pdb(struc, unit, error=error)
   close(unit)

end subroutine test_invalid3_pdb


end module test_write_pdb

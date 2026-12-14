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

!> Validation and selection of PDB alternate locations
module mctc_io_pdb
   use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
   use mctc_env_accuracy, only : wp, i8
   use mctc_env_error, only : error_type, fatal_error
   use mctc_io_structure_info, only : pdb_data
   use mctc_io_utils, only : to_string
   implicit none
   private

   public :: valid_occupancy, check_alternate_locations, same_residue


contains


!> Check the occupancy before using it in a conformer score or writing it.
elemental logical function valid_occupancy(occ)

   !> Site occupancy
   real(wp), intent(in) :: occ

   valid_occupancy = ieee_is_finite(occ)
   if (valid_occupancy) valid_occupancy = occ >= 0.0_wp .and. occ <= 1.0_wp

end function valid_occupancy


!> Alternate identities can differ in residue name and ATOM/HETATM record type.
pure logical function same_residue(lhs, rhs)

   !> First atom record
   type(pdb_data), intent(in) :: lhs

   !> Second atom record
   type(pdb_data), intent(in) :: rhs

   same_residue = lhs%residue_number == rhs%residue_number .and. &
      & lhs%chains == rhs%chains .and. lhs%code == rhs%code .and. &
      & lhs%segid == rhs%segid

end function same_residue


!> Validate all sites and optionally select one conformer per residue on input.
subroutine check_alternate_locations(pdb, error, keep)

   !> Atom records in file order
   type(pdb_data), intent(in) :: pdb(:)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Atoms retained by the reader. The writer validates all conformers.
   logical, intent(out), optional :: keep(:)

   integer, allocatable :: first(:), next(:), atoms(:)
   integer :: i, j, slot, n
   character(len=1) :: best

   if (present(keep)) keep = .true.
   if (all(pdb%occupancy >= 1.0_wp)) then
      if (.not.present(keep) .or. all(pdb%loc == " ")) return
   end if

   ! Group interleaved residues by position. Building the lists backwards
   ! preserves file order for tie breaking, even for mixed ATOM/HETATM sites.
   allocate(first(2*size(pdb) + 1), source=0)
   allocate(next(size(pdb)), atoms(size(pdb)))
   do i = size(pdb), 1, -1
      slot = residue_slot(pdb(i), size(first))
      do while (first(slot) /= 0)
         if (same_residue(pdb(i), pdb(first(slot)))) exit
         slot = mod(slot, size(first)) + 1
      end do
      next(i) = first(slot)
      first(slot) = i
   end do

   do slot = 1, size(first)
      i = first(slot)
      if (i == 0) cycle
      n = 0
      do while (i /= 0)
         n = n + 1
         atoms(n) = i
         i = next(i)
      end do
      if (n == 1) cycle

      associate (residue => pdb(atoms(:n)))
         call check_sites(residue, error)
         if (allocated(error)) return

         if (present(keep)) then
            best = preferred_location(residue)
            do j = 1, n
               keep(atoms(j)) = residue(j)%loc == " " .or. residue(j)%loc == best
            end do
         end if
      end associate
   end do

end subroutine check_alternate_locations


!> Hash the residue position independently of residue name and record type.
pure integer function residue_slot(atom, nslots)

   !> Atom identifying the position
   type(pdb_data), intent(in) :: atom

   !> Number of slots in the residue table
   integer, intent(in) :: nslots

   character(len=6) :: key
   integer(i8) :: hash
   integer :: i

   key = atom%chains//atom%code//atom%segid
   hash = 0_i8
   do i = 1, len(key)
      hash = 31_i8*hash + ichar(key(i:i))
   end do
   residue_slot = int(modulo(hash + atom%residue_number, int(nslots, i8))) + 1

end function residue_slot


!> Repeated fractional sites require distinct nonblank identifiers.
subroutine check_sites(residue, error)

   !> Atom records for one residue
   type(pdb_data), intent(in) :: residue(:)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer :: i, j
   logical :: seen(0:255)
   character(len=:), allocatable :: site

   do i = 1, size(residue)
      if (residue(i)%occupancy >= 1.0_wp) cycle
      seen = .false.
      seen(ichar(residue(i)%loc)) = .true.
      do j = 1, size(residue)
         if (i == j .or. residue(i)%name /= residue(j)%name) cycle
         if (residue(i)%loc /= " " .and. residue(j)%loc /= " " .and. &
            & .not.seen(ichar(residue(j)%loc))) then
            seen(ichar(residue(j)%loc)) = .true.
            cycle
         end if

         site = "Repeated PDB atom '"//trim(adjustl(residue(i)%name))// &
            & "' in residue "//to_string(residue(i)%residue_number)
         if (residue(i)%loc == " " .or. residue(j)%loc == " ") then
            call fatal_error(error, site//" requires alternate location identifiers")
         else
            call fatal_error(error, site//" has duplicate alternate location "// &
               & "identifier '"//residue(j)%loc//"'")
         end if
         return
      end do
   end do

end subroutine check_sites


!> Select the first location with the highest mean occupancy.
pure function preferred_location(residue) result(best)

   !> Atom records for one residue in file order
   type(pdb_data), intent(in) :: residue(:)

   character(len=1) :: best
   real(wp), parameter :: threshold = sqrt(epsilon(1.0_wp))
   real(wp) :: total(0:255), score, highest
   integer :: number(0:255), i, loc

   best = " "
   if (all(residue%loc == " ")) return

   total = 0.0_wp
   number = 0
   do i = 1, size(residue)
      if (residue(i)%loc == " ") cycle
      loc = ichar(residue(i)%loc)
      total(loc) = total(loc) + residue(i)%occupancy
      number(loc) = number(loc) + 1
   end do

   highest = -1.0_wp
   do i = 1, size(residue)
      if (residue(i)%loc == " ") cycle
      loc = ichar(residue(i)%loc)
      score = total(loc) / real(number(loc), wp)
      if (score > highest + threshold) then
         best = residue(i)%loc
         highest = score
      end if
   end do

end function preferred_location


end module mctc_io_pdb

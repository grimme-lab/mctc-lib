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

!> Write Protein Data Bank coordinate records
module mctc_io_write_pdb
   use, intrinsic :: iso_fortran_env, only : error_unit
   use mctc_env_accuracy, only : wp
   use mctc_env_error, only : error_type, fatal_error
   use mctc_io_convert, only : autoaa
   use mctc_io_pdb, only : check_alternate_locations, same_residue, valid_occupancy
   use mctc_io_structure, only : structure_type
   use mctc_io_utils, only : to_string
   implicit none
   private

   public :: write_pdb


contains


!> Write all supplied conformers after validating their occupancies and sites.
subroutine write_pdb(mol, unit, number, error)

   !> Molecular structure
   type(structure_type), intent(in) :: mol

   !> Output file handle
   integer, intent(in) :: unit

   !> Model number for multi-model output
   integer, intent(in), optional :: number

   !> Validation error. Invalid input stops execution if omitted.
   type(error_type), allocatable, intent(out), optional :: error

   character(len=6) :: w1
   character(len=4) :: sym
   character(len=2) :: a_charge
   logical :: terminate_chain
   integer :: offset, iat, jat
   real(wp) :: xyz(3)
   type(error_type), allocatable :: local_error
   character(len=*), parameter :: pdb_format = &
      &  "(a6,i5,1x,a4,a1,a3,1x,a1,i4,a1,3x,3f8.3,2f6.2,6x,a4,a2,a2)"

   if (allocated(mol%pdb)) then
      call validate_pdb_occupancy(mol, local_error)
      if (allocated(local_error)) then
         if (present(error)) then
            call move_alloc(local_error, error)
            return
         else
            write(error_unit, "(a)") local_error%message
            error stop
         end if
      end if
   end if

   if (present(number)) write(unit, '("MODEL ",4x,i4)') number
   if (allocated(mol%pdb)) then
      offset = 0
      do iat = 1, mol%nat

         ! A change of record type can occur within one disordered residue.
         if (iat > 1) then
            associate (prev => mol%pdb(iat-1), curr => mol%pdb(iat))
               terminate_chain = prev%chains /= curr%chains
               if (prev%het .neqv. curr%het) then
                  terminate_chain = .not.same_residue(prev, curr)
               end if
               if (terminate_chain) then
                  write(unit, '("TER   ",i5,6x,a3,1x,a1,i4,a1)') iat + offset, &
                     & prev%residue, prev%chains, prev%residue_number, prev%code
                  offset = offset + 1
               end if
            end associate
         end if

         jat = iat + offset
         if (mol%pdb(iat)%het) then
            w1 = "HETATM"
         else
            w1 = "ATOM  "
         end if


         sym = adjustr(mol%sym(mol%id(iat))(1:2))
         xyz = mol%xyz(:,iat) * autoaa
         if (mol%pdb(iat)%charge < 0) then
            write(a_charge, '(i1,"-")') abs(mol%pdb(iat)%charge)
         else if (mol%pdb(iat)%charge > 0) then
            write(a_charge, '(i1,"+")') abs(mol%pdb(iat)%charge)
         else
            a_charge = "  "
         end if

         write(unit, pdb_format) &
            &  w1, jat, mol%pdb(iat)%name, mol%pdb(iat)%loc, &
            &  mol%pdb(iat)%residue, mol%pdb(iat)%chains, mol%pdb(iat)%residue_number, &
            &  mol%pdb(iat)%code, xyz, mol%pdb(iat)%occupancy, 0.0_wp, mol%pdb(iat)%segid, &
            &  sym, a_charge
      end do
   else
      do iat = 1, mol%nat
         w1 = "HETATM"
         sym = adjustr(mol%sym(mol%id(iat))(1:2))
         xyz = mol%xyz(:,iat) * autoaa
         a_charge = "  "

         write(unit, pdb_format) &
            &  w1, iat, sym, " ", &
            &  "UNK", "A", 1, " ", xyz, 1.0_wp, 0.0_wp, "    ", &
            &  sym, "  "
      end do
   end if

   if (present(number)) then
      write(unit, '("ENDMDL")')
   else
      write(unit, '("END")')
   end if

end subroutine write_pdb


!> Reject invalid annotations before writing any part of the model.
subroutine validate_pdb_occupancy(mol, error)

   !> Molecular structure with PDB annotations
   type(structure_type), intent(in) :: mol

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer :: iat

   do iat = 1, mol%nat
      if (.not.valid_occupancy(mol%pdb(iat)%occupancy)) then
         call fatal_error(error, "PDB occupancy must be in [0.0, 1.0], got "// &
            & "invalid value at atom "//to_string(iat))
         return
      end if
   end do

   call check_alternate_locations(mol%pdb, error)

end subroutine validate_pdb_occupancy


end module mctc_io_write_pdb

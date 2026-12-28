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

!> Unit tests for compressed sparse row neighborlists
module test_csrlist
   use mctc_csrlist, only : csr_list, new_csr_list, compute_grid, &
      & get_linked_cell, grid_type
   use mctc_cutoff, only : get_lattice_points, wrap_to_central_cell
   use mctc_env, only : wp, i8, timer_type, format_time
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, &
      & test_failed, check
   use mctc_io_math, only : outerprod
   use mctc_io_resize, only : resize
   use mctc_io_structure, only : structure_type, new
   use mctc_wignerseitz, only : wignerseitz_cell, new_wignerseitz_cell
   use testsuite_structure, only : get_structure
   implicit none
   private

   public :: collect_csrlist

   !> Tolerance for floating-point comparisons
   real(wp), parameter :: thr = 100*epsilon(1.0_wp)

   !> Tolerance for comparing image vectors built from different translations
   real(wp), parameter :: thr2 = sqrt(epsilon(1.0_wp))


contains


!> Collect all exported unit tests
subroutine collect_csrlist(testsuite)

   !> Collection of tests
   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   testsuite = [ &
      & new_unittest("grid-methane", test_grid_methane), &
      & new_unittest("grid-water", test_grid_water), &
      & new_unittest("grid-fullerene-cut-1", test_grid_fullerene_cut_1), &
      & new_unittest("grid-water-cut-1", test_grid_water_cut_1), &
      & new_unittest("grid-nacl", test_grid_nacl), &
      & new_unittest("grid-feo2", test_grid_feo2), &
      & new_unittest("grid-x02-1x1x4", test_grid_x02_114), &
      & new_unittest("distance-fullerene-cut-5", test_distance_fullerene_cut_5), &
      & new_unittest("distance-feo2-cut-5", test_distance_feo2_cut_5), &
      & new_unittest("csr-vs-verlet-water", test_list_water), &
      & new_unittest("csr-vs-verlet-methane", test_list_methane), &
      & new_unittest("csr-vs-verlet-fullerene", test_list_fullerene), &
      & new_unittest("csr-vs-verlet-nacl", test_list_nacl), &
      & new_unittest("csr-vs-verlet-feo2", test_list_feo2), &
      & new_unittest("csr-vs-verlet-x01", test_list_x01), &
      & new_unittest("csr-vs-verlet-x02", test_list_x02), &
      & new_unittest("csr-vs-verlet-x02-1x1x4", test_list_x02_114), &
      & new_unittest("csr-vs-verlet-x02-1x1x4-wrapped", test_list_x02_114_wrapped), &
      & new_unittest("csr-vs-verlet-x02-1x4x4-wrapped", test_list_x02_144_wrapped), &
      & new_unittest("csr-vs-verlet-mb01", test_list_mb01), &
      & new_unittest("csr-vs-verlet-mb02", test_list_mb02), &
      & new_unittest("csr-vs-verlet-water-complete", test_list_water_complete), &
      & new_unittest("csr-vs-verlet-methane-complete", test_list_methane_complete), &
      & new_unittest("csr-vs-verlet-fullerene-complete", test_list_fullerene_complete), &
      & new_unittest("csr-vs-verlet-mb09-complete", test_list_mb09_complete), &
      & new_unittest("csr-vs-verlet-mb10-complete", test_list_mb10_complete), &
      & new_unittest("csr-vs-verlet-nacl-complete", test_list_nacl_complete), &
      & new_unittest("csr-vs-verlet-feo2-complete", test_list_feo2_complete), &
      & new_unittest("csr-vs-verlet-x04-complete", test_list_x04_complete), &
      & new_unittest("csr-vs-verlet-x05-complete", test_list_x05_complete), &
      & new_unittest("nacl-wsc", test_nacl_wsc), &
      & new_unittest("feo2-wsc", test_feo2_wsc), &
      & new_unittest("wsc-parity-nacl", test_wsc_parity_nacl), &
      & new_unittest("wsc-parity-skewed", test_wsc_parity_skewed), &
      & new_unittest("wsc-parity-dense-images", test_wsc_parity_dense_images), &
      & new_unittest("wsc-parity-slab-2d", test_wsc_parity_slab), &
      & new_unittest("wsc-parity-wire-1d", test_wsc_parity_wire), &
      & new_unittest("wsc-reuse", test_wsc_reuse), &
      & new_unittest("empty-structure", test_empty_structure), &
      & new_unittest("csr-vs-verlet-slab-2d", test_list_slab), &
      & new_unittest("csr-vs-verlet-wire-1d", test_list_wire), &
      & new_unittest("single-atom-large-cell", test_single_atom_large_cell), &
      & new_unittest("single-atom-small-cell", test_single_atom_small_cell), &
      & new_unittest("csr-vs-verlet-nacl-reordered", test_list_nacl_reordered) &
      & ]

end subroutine collect_csrlist

!> Generate reference 1-based CSR list
subroutine gen_verlet(mol, trans, cutoff, row_ptr, col_ind, nltr, complete)

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Realspace cutoff for neighborlist generation
   real(wp), intent(in) :: cutoff

   !> Standard 1-based row pointer array of size (nat + 1)
   integer, intent(inout) :: row_ptr(:)

   !> Column indices / neighboring atom indices (nlat)
   integer, allocatable, intent(out) :: col_ind(:)

   !> Cell index of the neighboring atom
   integer, allocatable, intent(out) :: nltr(:)

   !> Whether a complete or a symmetrical upper-triangular map should be generated
   logical, intent(in) :: complete

   integer :: iat, jat, itr, nnz
   real(wp) :: r2, vec(3), cutoff2

   nnz = 0
   cutoff2 = cutoff**2

   call resize(col_ind, 10*mol%nat)
   call resize(nltr, 10*mol%nat)
   row_ptr(1) = 1

   do iat = 1, mol%nat
      ! 1. Insert Diagonal Element at start of row
      nnz = nnz + 1
      if (size(col_ind) < nnz) call resize(col_ind)
      if (size(nltr) < nnz) call resize(nltr)

      col_ind(nnz) = iat
      nltr(nnz) = 1

      ! 2. Off-Diagonal neighbors (inverse to fit the linked-cell list ordering)
      do jat = 1, mol%nat
         ! Skip lower triangle if incomplete
         if (.not. complete .and. jat < iat) cycle

         do itr = 1, size(trans, 2)
            ! The identity self-interaction (already added as diagonal) is
            ! skipped by the distance check, wherever the zero translation is
            vec(:) = mol%xyz(:, iat) - mol%xyz(:, jat) - trans(:, itr)
            r2 = sum(vec**2)
            if (r2 < epsilon(cutoff2) .or. r2 > cutoff2) cycle

            nnz = nnz + 1
            if (size(col_ind) < nnz) call resize(col_ind)
            if (size(nltr) < nnz) call resize(nltr)
            col_ind(nnz) = jat
            nltr(nnz) = itr
         end do
      end do
      row_ptr(iat + 1) = nnz + 1
   end do

   call resize(col_ind, nnz)
   call resize(nltr, nnz)

end subroutine gen_verlet

!> Replicate a structure along each lattice-vector direction
subroutine make_supercell(mol, rep)

   !> Structure to replicate
   type(structure_type), intent(inout) :: mol

   !> Replication factors along the three lattice vectors
   integer, intent(in) :: rep(3)

   real(wp), allocatable :: xyz(:, :), lattice(:, :)
   integer, allocatable :: num(:)
   integer :: i, j, k, l, c

   num = [(mol%num(mol%id), i=1, product(rep))]
   lattice = reshape(&
      [rep(1)*mol%lattice(:, 1), rep(2)*mol%lattice(:, 2), rep(3)*mol%lattice(:, 3)], &
      shape(mol%lattice))
   allocate(xyz(3, product(rep)*mol%nat))
   c = 0
   do i = 0, rep(1)-1
      do j = 0, rep(2)-1
         do k = 0, rep(3)-1
            xyz(:, c+1:c+mol%nat) = mol%xyz &
               & + outerprod(matmul(mol%lattice, [real(wp):: i, j, k]), &
               & [(1.0_wp, l=1, mol%nat)])
            c = c + mol%nat
         end do
      end do
   end do

   call new(mol, num, xyz, lattice=lattice)
end subroutine make_supercell

subroutine test_grid_gen(error, mol, cutoff, ref_nxyz)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Reference grid dimensions
   integer, intent(in) :: ref_nxyz(3)

   type(grid_type) :: grid

   integer :: n_xyz(3)
   real(wp) :: lat_inv(3, 3), cell_w(3), det

   if (any(mol%periodic)) then
      call compute_grid(mol=mol, cutoff=cutoff, grid=grid, det=det, lat_inv=lat_inv)
      if (any(grid%n_xyz /= ref_nxyz)) then
         call test_failed(error, "Grid dimensions do not match reference.")
         write(*,*) "Generated grid:", grid%n_xyz
         write(*,*) "Reference grid:", ref_nxyz
      end if
   else
      call compute_grid(mol=mol, cutoff=cutoff, grid=grid, det=det, cell_w=cell_w)
      if (any(grid%n_xyz /= ref_nxyz)) then
         call test_failed(error, "Grid dimensions do not match reference.")
         write(*,*) "Generated grid:", grid%n_xyz
         write(*,*) "Reference grid:", ref_nxyz
      end if

      if (any(cell_w <= cutoff .and. grid%n_xyz > 1)) then
         call test_failed(error, "Linked-cell width is smaller than cutoff radius.")
         write(*,*) "Generated cell_width:", cell_w
         write(*,*) "Cutoff:", cutoff
      end if

   end if

end subroutine test_grid_gen

subroutine test_distance(error, mol, cutoff, trans, cmp)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   type(csr_list), allocatable :: list

   real(wp) :: vec(3)
   integer :: iat, jat
   integer(i8) :: kat, itr

   allocate(list)
   call new_csr_list(list, mol, error, cutoff=cutoff, trans=trans, complete=cmp)
   if (allocated(error)) return

   do iat = 1, mol%nat
      do kat = list%inl(iat) + 1, list%inl(iat+1) - 1
         jat = list%nlat(kat)
         if (allocated(list%nltr)) then
            do itr = list%inltr(kat), list%inltr(kat+1) - 1
               vec(:) = mol%xyz(:, iat) - mol%xyz(:, jat) - trans(:, list%nltr(itr))
               if (sum(vec**2) >= cutoff**2) then
                  call test_failed(error, &
                     & "The image in the neighborlist is outside the cutoff radius.")
                  return
               end if
            end do
         else
            vec(:) = mol%xyz(:, iat) - mol%xyz(:, jat)
            if (sum(vec**2) >= cutoff**2) then
               call test_failed(error, &
                  & "The pair in the neighborlist is outside the cutoff radius.")
               return
            end if
         end if
      end do
   end do

end subroutine test_distance

subroutine test_mol_list_gen(error, mol, cutoff, trans, cmp)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   type(csr_list), allocatable :: list

   integer, allocatable :: ref_ptr(:), ref_list(:), ref_nltr(:)
   integer :: iat, jat
   integer(i8) :: kat

   allocate(list)
   call new_csr_list(list, mol, error, cutoff=cutoff, trans=trans, complete=cmp)
   if (allocated(error)) return

   allocate(ref_ptr(mol%nat + 1))
   call gen_verlet(mol, trans, cutoff, ref_ptr, ref_list, ref_nltr, cmp)

   if (any(list%inl /= ref_ptr)) then
      call test_failed(error, "neighborlist pointer array does not match reference.")
      print"(20a)", "Generated pointer:"
      print"(10i6)", list%inl
      print"(20a)", "Reference pointer:"
      print"(10i6)", ref_ptr
   end if

   do iat = 1, mol%nat
      do kat = list%inl(iat), list%inl(iat+1) - 1
         jat = list%nlat(kat)
         if (.not. any(jat == ref_list(ref_ptr(iat):ref_ptr(iat+1)-1))) then
            call test_failed(error, "neighborlist array does not match reference.")
            print"(20a)", "Generated list:"
            print"(10i6)", list%nlat
            print"(20a)", "Reference list:"
            print"(10i6)", ref_list
            exit
         end if
         if (any(jat == list%nlat(kat+1:list%inl(iat+1)-1))) then
            call test_failed(error, "neighbors duplicates.")
            exit
         end if
      end do
   end do

end subroutine test_mol_list_gen

subroutine test_pbc_list_gen(error, mol, cutoff, trans, cmp)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   type(csr_list), allocatable :: list

   ! Reference list with one entry for every image
   integer, allocatable :: ref_ptr(:), ref_list(:), ref_nltr(:)
   integer, allocatable :: nimg(:)
   integer :: iat, jat, ref
   integer(i8) :: kat, itr

   allocate(list)
   call new_csr_list(list, mol, error, cutoff=cutoff, trans=trans, complete=cmp)
   if (allocated(error)) return

   allocate(ref_ptr(mol%nat + 1))
   call gen_verlet(mol, trans, cutoff, ref_ptr, ref_list, ref_nltr, cmp)

   if (size(list%inltr) /= size(list%nlat) + 1) then
      call test_failed(error, "Translation offsets do not match the neighborlist.")
      return
   end if

   ! The translation offsets cover the complete translation map
   if (list%inltr(1) /= 1_i8 &
      & .or. list%inltr(size(list%inltr)) /= size(list%nltr, kind=i8) + 1_i8) then
      call test_failed(error, "Translation offsets do not cover the translation map.")
      return
   end if

   do iat = 1, mol%nat
      ! Number of reference images of every neighbor, the first entry of the
      ! reference row is the atom itself and not an image
      allocate(nimg(mol%nat), source=0)
      do ref = ref_ptr(iat) + 1, ref_ptr(iat+1) - 1
         nimg(ref_list(ref)) = nimg(ref_list(ref)) + 1
      end do

      ! Diagonal entry first, followed by every neighbor exactly once
      call check(error, list%nlat(list%inl(iat)), iat)
      if (allocated(error)) return
      call check(error, int(list%inl(iat+1) - list%inl(iat)) - 1, &
         & count(nimg > 0) - merge(1, 0, nimg(iat) > 0))
      if (allocated(error)) return

      do kat = list%inl(iat), list%inl(iat+1) - 1
         jat = list%nlat(kat)
         if (any(jat == list%nlat(kat+1:list%inl(iat+1)-1))) then
            call test_failed(error, "Neighbor is stored more than once.")
            return
         end if

         ! Only the diagonal entry may come without images
         if (jat /= iat .and. nimg(jat) == 0) then
            call test_failed(error, "Unexpected neighborlist entry.")
            return
         end if

         ! All images of the pair, each of them once
         call check(error, int(list%inltr(kat+1) - list%inltr(kat)), nimg(jat))
         if (allocated(error)) return
         do itr = list%inltr(kat), list%inltr(kat+1) - 1
            if (any(list%nltr(itr) == list%nltr(itr+1:list%inltr(kat+1)-1))) then
               call test_failed(error, "Translation is stored more than once.")
               return
            end if
            if (.not. any(ref_list(ref_ptr(iat)+1:ref_ptr(iat+1)-1) == jat .and. &
               & ref_nltr(ref_ptr(iat)+1:ref_ptr(iat+1)-1) == list%nltr(itr))) then
               call test_failed(error, "Translation does not match the reference.")
               return
            end if
         end do
      end do
      deallocate(nimg)
   end do

end subroutine test_pbc_list_gen

subroutine test_wsc(error, mol, cutoff, cmp, ref_list, ref_nimg)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   !> Reference neighborlist
   integer, intent(in) :: ref_list(:)

   !> Reference array of the number of translation images
   integer, intent(in) :: ref_nimg(:)

   type(csr_list), allocatable :: list
   type(wignerseitz_cell) :: wsc
   integer :: iat, jat, ntr, tridx
   integer(i8) :: itr, kat
   real(wp) :: vec(3)

   allocate(list)
   call new_csr_list(list, mol, error, wsc, cutoff=cutoff, complete=cmp)
   if (allocated(error)) return

   do iat = 1, mol%nat
      do kat = list%inl(iat), list%inl(iat+1) - 1
         jat = list%nlat(kat)
         ntr = wsc%nimg_list(kat)
         if (.not. any(jat == ref_list(list%inl(iat): list%inl(iat+1) - 1))) then
            call test_failed(error, "neighborlist array does not match reference.")
            print"(20a)", "Generated list:"
            print"(10i6)", list%nlat
            print"(20a)", "Reference list:"
            print"(10i6)", ref_list
            exit
         end if
         if (.not. ntr == ref_nimg(kat)) then
            call test_failed(error, &
               & "neighborlist WSC translations number array does not match " // &
               & "reference.")
            print"(20a)", "Generated translations:"
            print"(10i6)", wsc%nimg_list
            print"(20a)", "Reference translations:"
            print"(10i6)", ref_nimg
            exit
         end if
         do itr = wsc%itr_list(kat), wsc%itr_list(kat+1) - 1
            tridx = wsc%tridx_list(itr)
            vec = mol%xyz(:, jat) - mol%xyz(:, iat) &
               & + wsc%trans(:, wsc%tridx_list(itr))
            if (sum(vec**2) >= cutoff**2) then
               call test_failed(error, &
                  & "The pair in the neighborlist is outside the cutoff radius.")
               exit
            end if
         end do
      end do
   end do

end subroutine test_wsc

subroutine test_grid_methane(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 1 ]

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "methane")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_methane

subroutine test_grid_water(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 1 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "water")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_water

subroutine test_grid_fullerene_cut_1(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 13, 13, 13 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 1.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "fullerene")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_fullerene_cut_1

subroutine test_grid_water_cut_1(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 3, 1 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 1.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "water")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_water_cut_1

subroutine test_grid_nacl(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 1 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "nacl")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_nacl

subroutine test_grid_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 1 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "feo2")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_feo2

subroutine test_grid_x02_114(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 3 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)
   integer, parameter :: supercell(3) = [1, 1, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_x02_114

subroutine test_distance_fullerene_cut_5(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 5.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "fullerene")

   call test_distance(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_distance_fullerene_cut_5

subroutine test_distance_feo2_cut_5(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 5.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "feo2")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_distance(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_distance_feo2_cut_5

subroutine test_list_water(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_ptr(4) = [&
      & 1, 4, 6, &
      & 7]
   integer, parameter :: ref_list(6) = [&
      & 1, 2, 3, &
      & 2, 3, 3]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "water")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_water

subroutine test_list_methane(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_ptr(6) = [&
      & 1, 6, 10, &
      & 13, 15, 16]
   integer, parameter :: ref_list(15) = [&
      & 1, 2, 3, &
      & 4, 5, 2, &
      & 3, 4, 5, &
      & 3, 4, 5, &
      & 4, 5, 5]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "methane")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_methane

subroutine test_list_fullerene(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "fullerene")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_fullerene

subroutine test_list_nacl(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "nacl")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_nacl

subroutine test_list_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "feo2")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_feo2

subroutine test_list_x01(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "x01")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_x01


subroutine test_list_x02(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "x02")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_x02


subroutine test_list_x02_114(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)
   integer, parameter :: supercell(3) = [1, 1, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_x02_114


!> Direct translation lookup along one direction, two directions are too short
subroutine test_list_x02_114_wrapped(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)
   integer, parameter :: supercell(3) = [1, 1, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_x02_114_wrapped


!> Direct translation lookup along two directions, one direction is too short
subroutine test_list_x02_144_wrapped(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)
   integer, parameter :: supercell(3) = [1, 4, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_x02_144_wrapped


subroutine test_list_mb01(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "mindless01")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_mb01

subroutine test_list_mb02(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "mindless02")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_list_mb02

subroutine test_list_water_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "water")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_water_complete

subroutine test_list_methane_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "methane")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_methane_complete

subroutine test_list_fullerene_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "fullerene")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_fullerene_complete

subroutine test_list_mb09_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "mindless09")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_mb09_complete

subroutine test_list_mb10_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   allocate(trans(3, 1))
   trans = 0.0_wp

   call get_structure(mol, "mindless10")

   call test_mol_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_mb10_complete

subroutine test_list_nacl_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "nacl")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_nacl_complete

subroutine test_list_feo2_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "feo2")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_feo2_complete

subroutine test_list_x04_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "x04")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_x04_complete

subroutine test_list_x05_complete(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "x05")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_x05_complete

subroutine test_nacl_wsc(error)
   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   ! Reference neighborlist
   integer, parameter :: ref_list(3) = [1, 2, 2]
   ! Reference array of the number of translation images
   integer, parameter :: ref_nimg(3) = [12, 6, 12]

   call get_structure(mol, "nacl")
   call test_wsc(error, mol, cutoff, .false., ref_list, ref_nimg)

end subroutine test_nacl_wsc

subroutine test_feo2_wsc(error)
   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp

   ! Reference neighborlist
   integer, parameter :: ref_list(6) = [1, 3, 2, 2, 3, 3]
   ! Reference array of the number of translation images
   integer, parameter :: ref_nimg(6) = [6, 3, 3, 6, 3, 6]

   call get_structure(mol, "feo2")
   call test_wsc(error, mol, cutoff, .false., ref_list, ref_nimg)

end subroutine test_feo2_wsc


!> Compare the CSR Wigner-Seitz images with the dense Wigner-Seitz cell
subroutine test_wsc_parity_gen(error, mol, cutoff)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   type(csr_list) :: list
   type(wignerseitz_cell) :: dense, wsc
   integer :: iat, jat, img, jmg, nimg, nref
   integer(i8) :: kat, itr
   real(wp) :: rij(3), vec(3), ref(3), r2
   logical :: found

   call new_wignerseitz_cell(dense, mol, error)
   if (allocated(error)) return

   call new_csr_list(list, mol, error, wsc, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return

   do iat = 1, mol%nat
      ! Every pair whose nearest image lies within the cutoff must be listed
      nref = 0
      do jat = 1, mol%nat
         if (jat == iat .or. dense%nimg(jat, iat) == 0) cycle
         rij = mol%xyz(:, iat) - mol%xyz(:, jat)
         r2 = sum((rij - dense%trans(:, dense%tridx(1, jat, iat)))**2)
         if (r2 <= cutoff**2) nref = nref + 1
      end do
      call check(error, int(list%inl(iat + 1) - list%inl(iat)) - 1, nref)
      if (allocated(error)) return

      do kat = list%inl(iat), list%inl(iat + 1) - 1
         jat = list%nlat(kat)
         nimg = wsc%nimg_list(kat)
         ! Diagonal entries carry no images if the self images lie beyond the cutoff
         if (jat == iat .and. nimg == 0) cycle

         call check(error, nimg, dense%nimg(jat, iat))
         if (allocated(error)) return

         ! Compare the physical image vectors, which are independent of the
         ! translation ordering
         rij = mol%xyz(:, iat) - mol%xyz(:, jat)
         do img = 0, nimg - 1
            itr = wsc%itr_list(kat) + img
            vec = rij - wsc%trans(:, wsc%tridx_list(itr))
            found = .false.
            do jmg = 1, dense%nimg(jat, iat)
               ref = rij - dense%trans(:, dense%tridx(jmg, jat, iat))
               found = found .or. maxval(abs(vec - ref)) < thr2
            end do
            if (.not. found) then
               call test_failed(error, "CSR Wigner-Seitz image not selected by dense cell")
               return
            end if
         end do
      end do
   end do

end subroutine test_wsc_parity_gen


subroutine test_wsc_parity_nacl(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "nacl")
   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_nacl


subroutine test_wsc_parity_skewed(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   integer, parameter :: nat = 3
   integer, parameter :: num(nat) = [6, 8, 1]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.0_wp, 0.0_wp, 0.0_wp, &
      & 12.5_wp, 0.5_wp, 0.0_wp, &
      & -7.3_wp, 0.9_wp, 11.2_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      &  5.0_wp, 0.0_wp, 0.0_wp, &
      & 25.0_wp, 1.0_wp, 0.0_wp, &
      &  0.0_wp, 0.0_wp, 5.0_wp], &
      & [3, 3])

   ! Strongly skewed cell, nearest images lie several translations away
   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_skewed


subroutine test_wsc_parity_dense_images(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   integer, parameter :: nat = 2
   integer, parameter :: num(nat) = [6, 8]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      & 0.0_wp, 0.0_wp, 0.0_wp, &
      & 0.125_wp, 0.125_wp, 0.05_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 0.25_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 0.25_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 0.25_wp], &
      & [3, 3])

   ! Small cubic cell, more than 27 images compete within the switching interval
   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_dense_images


!> Slab periodic in two directions with unwrapped atoms spread perpendicular
!> to the periodic plane, the nonperiodic lattice vector is zero. Atoms 1 and 3
!> are neighbors across a periodic boundary of the central cell.
subroutine get_slab(mol)

   !> Molecular structure data
   type(structure_type), intent(out) :: mol

   integer, parameter :: nat = 8
   integer, parameter :: num(nat) = [6, 8, 1, 1, 6, 8, 1, 7]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.5_wp,  0.3_wp,  0.0_wp, &
      &  3.1_wp,  1.8_wp,  2.5_wp, &
      & 23.3_wp,  0.8_wp, -1.2_wp, &
      & -5.6_wp,  7.7_wp,  6.8_wp, &
      &  8.0_wp, -9.5_wp, 12.3_wp, &
      &  2.2_wp, 20.1_wp, 18.9_wp, &
      & 10.1_wp,  5.5_wp, 25.0_wp, &
      & -1.3_wp, -2.6_wp, 29.4_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 12.4_wp, 0.0_wp, 0.0_wp, &
      & 6.2_wp, 10.7387_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 0.0_wp], &
      & [3, 3])

   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .false.])

end subroutine get_slab


!> Wire periodic along the second lattice vector with unwrapped atoms, the
!> nonperiodic lattice vectors are zero and arbitrary. Atoms 1 and 7 are
!> neighbors across a periodic boundary of the central cell.
subroutine get_wire(mol)

   !> Molecular structure data
   type(structure_type), intent(out) :: mol

   integer, parameter :: nat = 8
   integer, parameter :: num(nat) = [6, 8, 1, 1, 6, 8, 1, 7]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.0_wp,  0.0_wp,  0.0_wp, &
      &  1.5_wp, -0.5_wp,  2.0_wp, &
      &  7.2_wp,  9.1_wp, -1.5_wp, &
      & -4.0_wp, -7.5_wp,  3.3_wp, &
      &  2.5_wp,  1.0_wp, -6.0_wp, &
      & 13.0_wp, 15.5_wp,  4.4_wp, &
      & -7.0_wp, -8.5_wp,  0.8_wp, &
      &  5.5_wp, -2.2_wp, -3.7_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 0.0_wp, 0.0_wp, 0.0_wp, &
      & 6.0_wp, 8.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 60.0_wp], &
      & [3, 3])

   call new(mol, num, xyz, lattice=lattice, periodic=[.false., .true., .false.])

end subroutine get_wire


subroutine test_wsc_parity_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   ! Cutoffs giving three, two, and one linked cells along the periodic directions
   call get_slab(mol)
   call test_wsc_parity_gen(error, mol, 3.5_wp)
   if (allocated(error)) return

   call test_wsc_parity_gen(error, mol, 5.0_wp)
   if (allocated(error)) return

   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_slab


subroutine test_wsc_parity_wire(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_wire(mol)
   call test_wsc_parity_gen(error, mol, 6.0_wp)

end subroutine test_wsc_parity_wire


subroutine test_list_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 3.5_wp
   real(wp), allocatable :: trans(:, :)

   call get_slab(mol)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return

   ! Wrapped atoms and three cells along the periodic directions use the
   ! direct translation lookup of the linked cells
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_slab


subroutine test_list_wire(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 6.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_wire(mol)
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return

   ! Wrapped atoms and three cells along the periodic direction use the
   ! direct translation lookup of the linked cells
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call get_lattice_points(mol%periodic, mol%lattice, 3.3_wp, trans, error)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, 3.3_wp, trans=trans, cmp=.true.)

end subroutine test_list_wire


!> Regression test for reusing a wignerseitz_cell across new_csr_list calls
subroutine test_wsc_reuse(error)
   type(error_type), allocatable, intent(out) :: error
   type(structure_type) :: mol
   type(csr_list) :: list
   type(wignerseitz_cell) :: wsc

   call get_structure(mol, "nacl")
   call new_csr_list(list, mol, error, wsc=wsc, cutoff=5.0_wp)
   if (allocated(error)) return
   call new_csr_list(list, mol, error, wsc=wsc, cutoff=29.0_wp)
   if (allocated(error)) return
   if (any(wsc%nimg_list /= [12, 6, 12])) then
      call test_failed(error, "Unexpected image counts after reusing wignerseitz_cell")
      return
   end if

   mol%nat = 0
   call new_csr_list(list, mol, error, wsc=wsc, cutoff=5.0_wp)
   if (allocated(error)) return
   call check(error, size(wsc%nimg_list), 0)

end subroutine test_wsc_reuse


!> Index arrays of an empty structure are allocated with zero size
subroutine test_empty_structure(error)
   type(error_type), allocatable, intent(out) :: error
   type(structure_type) :: mol
   type(csr_list) :: list

   call get_structure(mol, "nacl")
   mol%nat = 0
   call new_csr_list(list, mol, error, cutoff=5.0_wp)
   if (allocated(error)) return
   if (.not.allocated(list%nlat) .or. .not.allocated(list%nltr) &
      & .or. .not.allocated(list%inltr)) then
      call test_failed(error, "Index arrays of an empty structure are not allocated")
      return
   end if
   call check(error, size(list%nlat) + size(list%nltr), 0)
   if (allocated(error)) return
   call check(error, size(list%inltr), 1)

end subroutine test_empty_structure


!> A single atom in a cell larger than the cutoff has no periodic self-images,
!> its diagonal entry carries an empty image list
subroutine test_single_atom_large_cell(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(csr_list) :: list
   real(wp), allocatable :: trans(:, :)

   real(wp), parameter :: cutoff = 5.0_wp
   real(wp), parameter :: xyz(3, 1) = 0.0_wp
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 20.0_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 20.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 20.0_wp], &
      & [3, 3])

   call new(mol, [6], xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call new_csr_list(list, mol, error, cutoff=cutoff, trans=trans)
   if (allocated(error)) return

   call check(error, size(list%nlat), 1)
   if (allocated(error)) return
   call check(error, size(list%inltr), 2)
   if (allocated(error)) return
   call check(error, size(list%nltr), 0)
   if (allocated(error)) return

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)

end subroutine test_single_atom_large_cell


!> A single atom in a cell smaller than the cutoff interacts only with its own
!> periodic images, all of them belong to the diagonal entry
subroutine test_single_atom_small_cell(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(csr_list) :: list
   real(wp), allocatable :: trans(:, :)

   real(wp), parameter :: cutoff = 7.0_wp
   real(wp), parameter :: xyz(3, 1) = 0.0_wp
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 3.0_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 3.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 3.0_wp], &
      & [3, 3])

   call new(mol, [6], xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call new_csr_list(list, mol, error, cutoff=cutoff, trans=trans)
   if (allocated(error)) return

   call check(error, size(list%nlat), 1)
   if (allocated(error)) return
   if (size(list%nltr) <= 1) then
      call test_failed(error, "Periodic self-images are missing.")
      return
   end if

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return
   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_single_atom_small_cell


!> The neighborlist does not depend on the order of the translation vectors
subroutine test_list_nacl_reordered(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "nacl")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   ! Reverse the translations, the zero translation is no longer the first one
   trans = trans(:, size(trans, 2):1:-1)

   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.false.)
   if (allocated(error)) return
   call test_pbc_list_gen(error, mol, cutoff, trans=trans, cmp=.true.)

end subroutine test_list_nacl_reordered


end module test_csrlist

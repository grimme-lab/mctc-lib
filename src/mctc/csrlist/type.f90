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

!> @file mctc/csrlist/type.f90
!> A symmetric neighbor map given in a dense format like:
!>
!>   |   | 1 | 2 | 3 | 4 | 5 | 6 |
!>   |---|---|---|---|---|---|---|
!>   | 1 |   | x |   | x | x |   |
!>   | 2 | x |   | x |   | x | x |
!>   | 3 |   | x |   | x |   | x |
!>   | 4 | x |   | x |   | x | x |
!>   | 5 | x | x |   | x |   |   |
!>   | 6 |   | x | x | x |   |   |
!>
!> is stored in compressed sparse row format: `nlat` identifies the neighboring
!> atom and the index array `inl` maps the atomic index to the offset of its row.
!>
!> ```
!> inl   =     1,       4,          8,      11,         15,      18,     21
!> nlat  =     2, 4, 5, 1, 3, 5, 6, 2, 4, 6, 1, 3, 5, 6, 1, 2, 4, 2, 3, 4
!> ```
!>
!> Every atom pair of the central cell is stored once, also in periodic systems,
!> so that the list is the sparsity pattern of an nat x nat matrix. The periodic
!> images of the pairs form a second-level list: the translations of the pair
!> `nlat(kat)` are `trans(:, nltr(itr))` with `itr` from `inltr(kat)` to
!> `inltr(kat+1)-1`. Each of them places an image of the neighbor at
!> `xyz(:, nlat(kat)) + trans(:, nltr(itr))` within the cutoff.
!>
!> ```
!> do kat = inl(iat), inl(iat+1) - 1
!>    jat = nlat(kat)
!>    do itr = inltr(kat), inltr(kat+1) - 1
!>       vec = xyz(:, iat) - xyz(:, jat) - trans(:, nltr(itr))
!> ```
!>
!> The first element of a row (`nlat(inl(i))`) is the diagonal entry of the atom
!> itself, which is always present. Its images are the periodic images of the
!> atom, excluding the atom itself, and can be empty. Either the full matrix
!> (complete mode) or only its upper triangular part is stored.
!>
!> With a Wigner-Seitz cell the second-level list holds the nearest images of
!> each pair and is stored in the Wigner-Seitz cell instead.
!>
!> The slice `nlat(inl(i):inl(i+1)-1)` can be handed to standard CSR libraries
!> (MKL, cuSPARSE) directly.
!>
!> Construction proceeds in three stages:
!>  1. `sort_atoms` sorts the atoms into a linked cell grid,
!>  2. `build_stencil` fixes which cells are scanned around each cell,
!>  3. `neighbor_pass` walks the grid twice, once to size the CSR arrays and
!>     once to fill them.
!>
!> References:
!>
!> Verlet neighborlist:
!>
!> L. Verlet,
!> *Phys. Rev.*, **1967**, 159, 98.
!> DOI: [10.1103/PhysRev.159.98](https://doi.org/10.1103/PhysRev.159.98)
!>
!> Linked-cell algorithm:
!>
!> R. W. Hockney, S. P. Goel, and J. W. Eastwood,
!> *J. Comput. Phys.*, **1974**, 14, 148.
!> DOI: [10.1016/0021-9991(74)90010-2](https://doi.org/10.1016/0021-9991(74)90010-2)
!>
!> Hybrid approach combining Verlet and linked-cell algorithms:
!>
!> D. Yao, J. Wang, and Q. Cheng,
!> *Comput. Phys. Commun.*, **2004**, 161, 27.
!> DOI: [10.1016/j.cpc.2004.04.004](https://doi.org/10.1016/j.cpc.2004.04.004)

module mctc_csrlist_type
   use mctc_cutoff, only : get_lattice_points, get_periodic_axes
   use mctc_env, only : wp, i8, error_type, fatal_error
   use mctc_io, only : structure_type
   use mctc_io_math, only : matdet_3x3, matinv_3x3, crossprod
   use mctc_wignerseitz, only : wignerseitz_cell, find_wsc_pairs, &
      & get_wignerseitz_translations
   implicit none
   private

   public :: csr_list, new_csr_list, compute_grid, get_linked_cell, grid_type

   !> Neighborlist in CSR format
   type :: csr_list

      !> Realspace cutoff for neighborlist generation
      real(wp), allocatable :: cutoff

      !> Complete asymmetric neighborlist flag
      logical :: complete

      !> Offset index in the neighbor map
      integer(i8), allocatable :: inl(:)

      !> Index of the neighboring atom
      integer, allocatable :: nlat(:)

      !> Offset index of each neighbor in the translation map, only allocated for
      !> periodic systems without Wigner-Seitz cell
      integer(i8), allocatable :: inltr(:)

      !> Indices of the lattice translations of each neighbor, only allocated for
      !> periodic systems without Wigner-Seitz cell
      integer, allocatable :: nltr(:)

      !> Lattice translation vectors
      real(wp), allocatable :: trans(:, :)
   end type csr_list


   !> Cell-sorted linked cell grid used during the neighbor search
   type :: grid_type

      !> Number of linked cells along the x, y and z direction
      integer :: n_xyz(3) = 1

      !> Total number of linked cells
      integer :: ncell = 0

      !> Periodic boundaries flag of the grid
      logical :: periodic = .false.

      !> Periodic boundaries flag of each grid direction
      logical :: pbc(3) = .false.

      !> Periodic directions with at least 3 linked cells, along which the lattice
      !> shift of a neighboring linked cell follows directly from the PBCs
      logical :: direct(3) = .false.

      !> If true, every neighboring linked cell has at most one translation
      logical :: single = .false.

      !> Stencil offsets of the cells scanned for each cell
      integer, allocatable :: off(:, :)

      !> Offset of each cell into the cell-ordered atom list, size ncell + 1
      integer, allocatable :: start(:)

      !> Atom index of each entry of the cell-ordered atom list
      integer, allocatable :: cellatidx(:)

      !> Cell-ordered coordinates, kept as separate streams for vectorisation
      real(wp), allocatable :: x(:), y(:), z(:)

      !> Indices of the lattice translations, grouped by their pbc shift
      integer, allocatable :: trlist(:)

      !> First entry in `trlist` for each pbc shift in {-1,0,1}^3, the shift
      !> is zero along all directions without direct lookup
      integer :: trst(-1:1, -1:1, -1:1) = 1

      !> Last entry in `trlist` for each pbc shift in {-1,0,1}^3
      integer :: trfin(-1:1, -1:1, -1:1) = 0
   end type grid_type


   !> Default real-space cutoff
   real(wp), parameter :: cutoff_def = 29.0_wp

   !> Default non-periodic translation vector
   real(wp), parameter :: trans_def(3, 1) = 0.0_wp

   !> Default incomplete neighborlist mode
   logical, parameter :: complete_def = .false.

   !> Padding applied to non-periodic cell bounds
   real(wp), parameter :: buffer = 0.1_wp

   !> Relative tolerance used for fractional coordinates examination
   real(wp), parameter :: frac_tol = 1.0e-12_wp

   !> Tolerance for identifying a translation vector with an integer lattice shift
   real(wp), parameter :: shift_tol = 1.0e-8_wp


contains

!> Create a neighborlist for a geometry and cutoff
subroutine new_csr_list(self, mol, error, wsc, cutoff, trans, complete)

   !> Instance of the neighborlist
   type(csr_list), intent(out) :: self

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Error status, zero on success
   type(error_type), allocatable, intent(out) :: error

   !> Wigner-Seitz cell type, enables the Wigner-Seitz image search
   type(wignerseitz_cell), intent(out), optional :: wsc

   !> Realspace cutoff for neighborlist generation
   real(wp), intent(in), optional :: cutoff

   !> Lattice translation vectors for periodic systems
   real(wp), intent(in), optional :: trans(:, :)

   !> Flag for complete neighborlist generation
   logical, intent(in), optional :: complete

   allocate(self%cutoff)
   self%cutoff = cutoff_def
   if (present(cutoff)) self%cutoff = cutoff

   self%complete = complete_def
   if (present(complete)) self%complete = complete

   if (present(trans)) self%trans = trans

   if (any(mol%periodic) .and. present(wsc)) then
      ! Generate the neighborlist and wsc type objects simultaneously
      call build_list(self, mol, error, wsc)
   else
      ! Generate the CSR neighborlist for molecular or periodic systems
      call build_list(self, mol, error)
   end if

end subroutine new_csr_list

!> Build the CSR neighborlist for a structure
subroutine build_list(self, mol, error, wsc)

   !> Instance of the neighborlist
   type(csr_list), intent(inout) :: self

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Error status
   type(error_type), allocatable, intent(out) :: error

   !> Wigner-Seitz cell type
   type(wignerseitz_cell), intent(out), optional :: wsc

   type(grid_type) :: grid

   logical :: periodic, use_wsc, lshift
   integer :: nat, iat, itr, nself, nimg_max, nimg_count
   integer(i8) :: npair, nimgs, kat
   real(wp) :: cutoff2, lat_inv(3, 3), cell_w(3), min_xyz(3), zero_vec(3), r2, det

   integer, allocatable :: cnt(:), icnt(:), self_tridx(:)
   integer(i8), allocatable :: tridx(:)
   real(wp), allocatable :: trans(:, :)

   nat = mol%nat
   cutoff2 = self%cutoff**2
   periodic = any(mol%periodic)
   use_wsc = present(wsc)
   nimg_max = 0
   nself = 0
   min_xyz = 0.0_wp

   ! 1. Generate lattice translations
   if (use_wsc) then
      call get_wignerseitz_translations(mol, trans, error)
      if (allocated(error)) return

      self%trans = trans
      call move_alloc(trans, wsc%trans)
   else if (.not. allocated(self%trans)) then
      if (periodic) then
         call get_lattice_points(mol%periodic, mol%lattice, self%cutoff, trans, error)
         if (allocated(error)) return

         call move_alloc(trans, self%trans)
      else
         self%trans = trans_def
      end if
   end if

   if (allocated(self%inl)) deallocate(self%inl)
   allocate(self%inl(nat + 1), source=1_i8)
   if (nat <= 0) then
      allocate(self%nlat(0))
      if (use_wsc) then
         allocate(wsc%nimg_list(0))
         allocate(wsc%itr_list(1), source=1_i8)
         allocate(wsc%tridx_list(0))
      else if (periodic) then
         allocate(self%inltr(1), source=1_i8)
         allocate(self%nltr(0))
      end if
      return
   end if

   ! 2. Linked cell grid. Each orthogonal height of the linked-cell is larger
   ! or equal to the cutoff distance.
   call compute_grid(mol, self%cutoff, grid, det, lat_inv, cell_w, min_xyz)
   ! Fill the atoms into the linked-cell grid and sort them accordingly
   call sort_atoms(mol, grid, lat_inv, min_xyz, cell_w, lshift)

   ! 3. Stencil of neighboring linked cells examined around each cell.
   call build_stencil(grid)
   ! Translations to examine for each linked cell of the stencil. The lookup
   ! requires all atoms to be in the primitive cell, and the Wigner-Seitz search
   ! always compares all images.
   call build_shift_map(grid, self%trans, lat_inv, &
      & periodic .and. .not. use_wsc .and. .not. lshift)

   ! 4. Resolve diagonal self-images, which are independent of the atom.
   ! An image list with one entry per translation holds all images.
   allocate(self_tridx(size(self%trans, 2)))
   if (use_wsc) then
      zero_vec = 0.0_wp
      call find_wsc_pairs(self%trans, zero_vec, nimg_count, self_tridx, r2)
      if (nimg_count > 0 .and. r2 <= cutoff2) nself = nimg_count
   else if (periodic) then
      do itr = 1, size(self%trans, 2)
         r2 = sum(self%trans(:, itr)**2)
         if (r2 > cutoff2 .or. r2 < epsilon(0.0_wp)) cycle
         nself = nself + 1
         self_tridx(nself) = itr
      end do
   end if
   nimg_max = nself

   ! 5. Counting pass, determines the exact size of every CSR array
   allocate(cnt(nat), source=0)
   allocate(icnt(nat), source=0)
   allocate(tridx(nat + 1), source=1_i8)
   call neighbor_pass(self, grid, use_wsc, .false., cnt, icnt, tridx, &
      & self_tridx(:nself), nimg_max, error)
   if (allocated(error)) return

   ! 6. Offsets of each atom in the neighbor and the translation map
   do iat = 1, nat
      self%inl(iat + 1) = self%inl(iat) + int(cnt(iat), i8) + 1_i8
      tridx(iat + 1) = tridx(iat) + int(icnt(iat), i8)
   end do
   npair = self%inl(nat + 1) - 1_i8
   nimgs = tridx(nat + 1) - 1_i8

   ! 7. Allocate the CSR arrays
   allocate(self%nlat(npair))
   if (periodic) then
      allocate(self%inltr(npair + 1))
      allocate(self%nltr(nimgs))
      self%inltr(npair + 1) = nimgs + 1_i8
   end if

   ! 8. Filling pass
   call neighbor_pass(self, grid, use_wsc, .true., cnt, icnt, tridx, &
      & self_tridx(:nself), nimg_max, error)
   if (allocated(error)) return

   ! 9. The Wigner-Seitz images belong to the Wigner-Seitz cell
   if (use_wsc) then
      wsc%nimg_max = nimg_max
      allocate(wsc%nimg_list(npair))
      do kat = 1_i8, npair
         wsc%nimg_list(kat) = int(self%inltr(kat + 1) - self%inltr(kat))
      end do
      call move_alloc(self%inltr, wsc%itr_list)
      call move_alloc(self%nltr, wsc%tridx_list)
   end if

end subroutine build_list

!> Counting and filling pass over all cell pairs
subroutine neighbor_pass(self, grid, use_wsc, lstore, cnt, icnt, tridx, &
   & self_tridx, nimg_max, error)

   !> Instance of the neighborlist, filled if lstore is set
   type(csr_list), intent(inout) :: self

   !> Cell-sorted linked cell grid
   type(grid_type), intent(in) :: grid

   !> Select the nearest images instead of all images within the cutoff
   logical, intent(in) :: use_wsc

   !> Store the entries instead of counting them
   logical, intent(in) :: lstore

   !> Number of neighbors of each atom, excluding the diagonal entry
   integer, intent(inout) :: cnt(:)

   !> Number of images of each atom, including the diagonal entry
   integer, intent(inout) :: icnt(:)

   !> Offset of each atom in the translation map, only used when storing
   integer(i8), intent(in) :: tridx(:)

   !> Translation indices of the diagonal entry
   integer, intent(in) :: self_tridx(:)

   !> Largest number of images found for a single pair
   integer, intent(inout) :: nimg_max

   !> Error message, set if the two passes disagree
   type(error_type), allocatable, intent(out) :: error

   integer :: nsten, nmax, nself
   integer :: ic, shift, ns, jc, lcatidx, lcatidxst, lcatidxfin
   integer :: checkat, checkatst, checkatfin, tr, trst, trfin
   integer :: iat, jat, nn, nnst, inn, nimgs, nimg_count
   integer(i8) :: pos, itp, itpst
   real(wp) :: cutoff2, xi, yi, zi, xit, yit, zit, dx, dy, dz, r2, r2_min, vec(3)
   logical :: lnltr, complete
   real(wp), allocatable :: trans(:, :)

   integer, allocatable :: jcl(:), itrl(:, :), tridx_arr(:)

   nsten = size(grid%off, 2)
   nself = size(self_tridx)
   cutoff2 = self%cutoff**2
   complete = self%complete
   ! Same order as in the translation lookup, to scan them contiguously
   trans = self%trans(:, grid%trlist)
   lnltr = grid%periodic
   nmax = 0

   !$omp parallel default(none)&
   !$omp& private(ic, shift, ns, jc, lcatidx, lcatidxst, lcatidxfin) &
   !$omp& private(checkat, checkatst, checkatfin, tr, trst, trfin) &
   !$omp& private(iat, jat, nn, nnst, inn, nimgs, nimg_count, tridx_arr) &
   !$omp& private(pos, itp, itpst) &
   !$omp& private(xi, yi, zi, xit, yit, zit, dx, dy, dz, r2, r2_min, vec) &
   !$omp& private(jcl, itrl) &
   !$omp& shared(grid, error, self, lstore, tridx, cnt, icnt, nself, self_tridx) &
   !$omp& shared(cutoff2, complete, use_wsc, lnltr, nsten, trans) &
   !$omp& reduction(max: nmax)
   ! An image list with one entry per translation holds all images of a pair
   allocate(jcl(nsten), itrl(2, nsten), tridx_arr(size(trans, 2)))

   !$omp do schedule(runtime)
   ! Loop over all cells in the grid instead of each individual atom
   do ic = 1, grid%ncell
      lcatidxst = grid%start(ic)
      lcatidxfin = grid%start(ic + 1) - 1
      if (lcatidxfin < lcatidxst) cycle

      ! A. Obtain which neighboring cells are should be examined
      call resolve_stencil(grid, ic, jcl, itrl, ns)

      ! B. Loop over all atoms in the current cell
      do lcatidx = lcatidxst, lcatidxfin
         iat = grid%cellatidx(lcatidx)
         xi = grid%x(lcatidx)
         yi = grid%y(lcatidx)
         zi = grid%z(lcatidx)

         nn = 0
         nimgs = nself
         pos = 0_i8
         itp = 0_i8

         ! C. Inject the diagonal (self-interaction) at position one
         if (lstore) then
            pos = self%inl(iat)
            self%nlat(pos) = iat
            if (lnltr) then
               itp = tridx(iat)
               self%inltr(pos) = itp
               self%nltr(itp:itp + nself - 1) = self_tridx
            end if
         end if

         ! D. Examine the neighboring linked cells. Every linked cell is visited
         ! once, all images of a pair are found together.
         do shift = 1, ns
            jc = jcl(shift)
            checkatst = grid%start(jc)
            checkatfin = grid%start(jc + 1) - 1
            if (checkatfin < checkatst) cycle

            ! Atoms are sorted within a linked cell, the upper triangular mode
            ! only requires those with a larger index
            if (.not. complete) then
               checkatst = lower_bound(grid%cellatidx, checkatst, checkatfin, iat + 1)
               if (checkatst > checkatfin) cycle
            end if

            ! Translations to examine for the atoms of the linked cell
            trst = itrl(1, shift)
            trfin = itrl(2, shift)

            ! E. Examine the interatomic distances, a single translation gives
            ! at most one image of each atom
            if (.not. lnltr .or. grid%single) then
               xit = xi - trans(1, trst)
               yit = yi - trans(2, trst)
               zit = zi - trans(3, trst)
               nnst = nn
               do checkat = checkatst, checkatfin
                  dx = xit - grid%x(checkat)
                  dy = yit - grid%y(checkat)
                  dz = zit - grid%z(checkat)
                  r2 = dx*dx + dy*dy + dz*dz
                  if (r2 > cutoff2 .or. r2 < epsilon(0.0_wp)) cycle
                  nn = nn + 1
                  if (lstore) self%nlat(pos + nn) = grid%cellatidx(checkat)
               end do
               if (lstore .and. lnltr) then
                  itpst = itp + nimgs - nnst - 1
                  do inn = nnst + 1, nn
                     self%inltr(pos + inn) = itpst + inn
                     self%nltr(itpst + inn) = grid%trlist(trst)
                  end do
               end if
               nimgs = nimgs + nn - nnst
               if (nn > nnst) nmax = max(nmax, 1)
               cycle
            end if

            ! Collect all images of each atom in the linked cell
            do checkat = checkatst, checkatfin
               jat = grid%cellatidx(checkat)
               if (jat == iat) cycle

               nimg_count = 0
               if (use_wsc) then
                  vec(1) = xi - grid%x(checkat)
                  vec(2) = yi - grid%y(checkat)
                  vec(3) = zi - grid%z(checkat)
                  call find_wsc_pairs(trans, vec, nimg_count, tridx_arr, r2_min)
                  if (r2_min > cutoff2) cycle
               else
                  xit = xi - grid%x(checkat)
                  yit = yi - grid%y(checkat)
                  zit = zi - grid%z(checkat)
                  do tr = trst, trfin
                     dx = xit - trans(1, tr)
                     dy = yit - trans(2, tr)
                     dz = zit - trans(3, tr)
                     r2 = dx*dx + dy*dy + dz*dz
                     if (r2 > cutoff2 .or. r2 < epsilon(0.0_wp)) cycle
                     nimg_count = nimg_count + 1
                     tridx_arr(nimg_count) = tr
                  end do
               end if
               if (nimg_count <= 0) cycle

               nn = nn + 1
               nmax = max(nmax, nimg_count)
               if (lstore) then
                  self%nlat(pos + nn) = jat
                  if (lnltr) then
                     self%inltr(pos + nn) = itp + nimgs
                     self%nltr(itp + nimgs:itp + nimgs + nimg_count - 1) = &
                        & grid%trlist(tridx_arr(1:nimg_count))
                  end if
               end if
               nimgs = nimgs + nimg_count
            end do
         end do

         if (lstore) then
            ! Check that the number of neighbors matches the expected count
            if (nn /= cnt(iat) .or. nimgs /= icnt(iat)) then
               call fatal_error(error, "[Fatal] counting and filling pass of "// &
                  & "the neighborlist disagree")
               exit
            end if
         else
            cnt(iat) = nn
            icnt(iat) = nimgs
            ! Check that the neighbor counts are non-negative
            if (cnt(iat) < 0 .or. icnt(iat) < 0) then
               call fatal_error(error, "[Fatal] neighborlist of a single atom "// &
                  & "exceeds the addressable range of the CSR index arrays")
               exit
            end if
         end if
      end do
   end do
   !$omp end do

   deallocate(jcl, itrl, tridx_arr)
   !$omp end parallel

   nimg_max = max(nimg_max, nmax)

end subroutine neighbor_pass

!> Resolve the stencil around one cell into the list of cells to scan
pure subroutine resolve_stencil(grid, ic, jcl, itrl, ns)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(in) :: grid

   !> Index of the cell the stencil is centred on
   integer, intent(in) :: ic

   !> Indices of the cells to scan
   integer, intent(out) :: jcl(:)

   !> First and last entry in the grouped translations of each cell
   integer, intent(out) :: itrl(:, :)

   !> Number of cells to scan
   integer, intent(out) :: ns

   integer :: nx, ny, nxy, d, shift, trst, trfin, icell(3), jcell(3), pshift(3)
   logical :: inside

   nx = grid%n_xyz(1)
   ny = grid%n_xyz(2)
   nxy = nx*ny

   icell(3) = (ic - 1)/nxy + 1
   icell(2) = mod((ic - 1)/nx, ny) + 1
   icell(1) = mod(ic - 1, nx) + 1

   ns = 0
   do shift = 1, size(grid%off, 2)
      ! Periodic directions wrap around, nonperiodic ones end at the grid
      inside = .true.
      pshift(:) = 0
      do d = 1, 3
         if (grid%pbc(d)) then
            call get_translation_index(icell(d) + grid%off(d, shift), grid%n_xyz(d), &
               & jcell(d), pshift(d))
            if (.not. grid%direct(d)) pshift(d) = 0
         else
            jcell(d) = icell(d) + grid%off(d, shift)
            inside = inside .and. jcell(d) >= 1 .and. jcell(d) <= grid%n_xyz(d)
         end if
      end do
      if (.not. inside) cycle

      ! A shift without a matching translation cannot contribute
      trst = grid%trst(pshift(1), pshift(2), pshift(3))
      trfin = grid%trfin(pshift(1), pshift(2), pshift(3))
      if (trfin < trst) cycle

      ns = ns + 1
      jcl(ns) = jcell(1) + nx*(jcell(2) - 1) + nxy*(jcell(3) - 1)
      itrl(:, ns) = [trst, trfin]
   end do

end subroutine resolve_stencil

!> Apply PBC to a linked cell index along one lattice direction,
!> returning the translated linked cell index and translation in {-1,0,1}
pure subroutine get_translation_index(cellindx, ncells, trcellindx, trindx)

   !> Non-periodic linked cell index
   integer, intent(in) :: cellindx

   !> Number of cells along this direction
   integer, intent(in) :: ncells

   !> Translated linked cell index
   integer, intent(out) :: trcellindx

   !> Lattice translation applied, one of -1, 0 and 1
   integer, intent(out) :: trindx

   trcellindx = cellindx
   trindx = 0
   if (trcellindx < 1) then
      trcellindx = trcellindx + ncells
      trindx = -1
   else if (trcellindx > ncells) then
      trcellindx = trcellindx - ncells
      trindx = 1
   end if

end subroutine get_translation_index

!> First position in the ascending range grid%cellatidx(checkatst:checkatfin)
!> not below jmin
pure function lower_bound(gat, checkatst, checkatfin, jmin) result(lo)

   !> Cell-ordered atom indices
   integer, intent(in) :: gat(:)

   !> Start of the search
   integer, intent(in) :: checkatst

   !> End of the search
   integer, intent(in) :: checkatfin

   !> Smallest acceptable atom index
   integer, intent(in) :: jmin

   !> Position of the first acceptable entry
   integer :: lo

   integer :: hi, mid

   lo = checkatst
   hi = checkatfin + 1
   do while (lo < hi)
      mid = (lo + hi)/2
      if (gat(mid) < jmin) then
         lo = mid + 1
      else
         hi = mid
      end if
   end do

end function lower_bound

!> Counting sort of all atoms into the linked cell grid
subroutine sort_atoms(mol, grid, lat_inv, min_xyz, cell_w, lshift)

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   !> Inverse of the lattice matrix
   real(wp), intent(in) :: lat_inv(3, 3)

   !> Origin of the grid
   real(wp), intent(in) :: min_xyz(3)

   !> Width of each grid cell
   real(wp), intent(in) :: cell_w(3)

   !> At least one atom lives outside the primitive cell
   logical, intent(out) :: lshift

   integer :: nat, ncell, nx, ny, nz, iat, ic, p, d, f, ix, iy, iz
   real(wp) :: fr(3), fw(3)
   integer, allocatable :: cidx(:), cursor(:)

   nat = mol%nat
   ncell = grid%ncell
   nx = grid%n_xyz(1)
   ny = grid%n_xyz(2)
   nz = grid%n_xyz(3)
   lshift = .false.

   allocate(cidx(nat))
   allocate(grid%start(ncell + 1), source=0)

   if (grid%periodic) then
      !$omp parallel do schedule(static) default(none) &
      !$omp& private(iat, fr, fw, f, d, ix, iy, iz, ic) reduction(.or.: lshift) &
      !$omp& shared(nat, nx, ny, nz, lat_inv, min_xyz, mol, grid, cidx)
      do iat = 1, nat
         fr = matmul(lat_inv, mol%xyz(:, iat) - min_xyz)
         do d = 1, 3
            ! Nonperiodic directions of the grid enclose all atoms
            if (.not. grid%pbc(d)) then
               fw(d) = fr(d)
               cycle
            end if
            f = floor(fr(d))
            fw(d) = fr(d) - f
            ! Snap round-off at the upper cell face back to the lower one
            if (fw(d) >= 1.0_wp - frac_tol) then
               fw(d) = 0.0_wp
               f = f + 1
            end if
            if (f /= 0) lshift = .true.
         end do
         ! Allocation is based on fractional coordinates
         ix = min(nx, max(1, int(fw(1)*nx) + 1))
         iy = min(ny, max(1, int(fw(2)*ny) + 1))
         iz = min(nz, max(1, int(fw(3)*nz) + 1))
         ic = ix + nx*(iy - 1) + nx*ny*(iz - 1)
         cidx(iat) = ic
         !$omp atomic
         grid%start(ic + 1) = grid%start(ic + 1) + 1
      end do
      !$omp end parallel do
   else
      ! Allocation is based on Cartesian coordinates
      !$omp parallel do schedule(static) default(none) &
      !$omp& private(iat, ix, iy, iz, ic) &
      !$omp& shared(nat, nx, ny, nz, mol, min_xyz, cell_w, grid, cidx)
      do iat = 1, nat
         ix = min(nx, max(1, int((mol%xyz(1, iat) - min_xyz(1))/cell_w(1)) + 1))
         iy = min(ny, max(1, int((mol%xyz(2, iat) - min_xyz(2))/cell_w(2)) + 1))
         iz = min(nz, max(1, int((mol%xyz(3, iat) - min_xyz(3))/cell_w(3)) + 1))
         ic = ix + nx*(iy - 1) + nx*ny*(iz - 1)
         cidx(iat) = ic
         !$omp atomic
         grid%start(ic + 1) = grid%start(ic + 1) + 1
      end do
      !$omp end parallel do
   end if

   grid%start(1) = 1
   do ic = 1, ncell
      grid%start(ic + 1) = grid%start(ic) + grid%start(ic + 1)
   end do

   ! Scatter in atom order, and the atoms of a cell sorted ascendingly
   allocate(cursor(ncell), source=grid%start(1:ncell))
   allocate(grid%cellatidx(nat))
   do iat = 1, nat
      ic = cidx(iat)
      grid%cellatidx(cursor(ic)) = iat
      cursor(ic) = cursor(ic) + 1
   end do

   ! Cell-ordered copy of the coordinates, split into three streams so that the
   ! inner loop reads three contiguous vectors instead of a strided one
   allocate(grid%x(nat), grid%y(nat), grid%z(nat))
   !$omp parallel do schedule(static) default(none) &
   !$omp& shared(nat, grid, mol) &
   !$omp& private(p, iat)
   do p = 1, nat
      iat = grid%cellatidx(p)
      grid%x(p) = mol%xyz(1, iat)
      grid%y(p) = mol%xyz(2, iat)
      grid%z(p) = mol%xyz(3, iat)
   end do
   !$omp end parallel do

end subroutine sort_atoms

!> Build the offsets of the neighboring linked cells: the 27 adjacent cells, or
!> all linked cells along periodic directions with fewer than 3 linked cells
subroutine build_stencil(grid)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   integer :: lo(3), hi(3)
   integer :: dim, di, dj, dk, nsten
   integer, allocatable :: off(:, :)

   grid%direct(:) = grid%pbc .and. grid%n_xyz >= 3

   do dim = 1, 3
      if (grid%pbc(dim) .and. .not. grid%direct(dim)) then
         ! Linked cells are several periodic images of each other
         lo(dim) = 0
         hi(dim) = grid%n_xyz(dim) - 1
      else
         lo(dim) = -1
         hi(dim) = 1
      end if
   end do

   allocate(off(3, product(hi - lo + 1)))
   nsten = 0
   do dk = lo(3), hi(3)
      do dj = lo(2), hi(2)
         do di = lo(1), hi(1)
            nsten = nsten + 1
            off(:, nsten) = [di, dj, dk]
         end do
      end do
   end do

   grid%off = off(:, :nsten)

end subroutine build_stencil

!> Group the translations by their integer lattice shift along the directions
!> with direct lookup. Neighboring linked cells along these directions only
!> require the translations of a single shift, while all translations are kept
!> along the other periodic directions.
subroutine build_shift_map(grid, trans, lat_inv, lookup)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   !> Lattice translation vectors
   real(wp), intent(in) :: trans(:, :)

   !> Inverse of the lattice matrix
   real(wp), intent(in) :: lat_inv(3, 3)

   !> Allow the lookup, otherwise all translations are kept for every shift
   logical, intent(in) :: lookup

   integer :: itr, ntr, i, j, k
   integer, allocatable :: ishift(:, :)
   real(wp) :: rshift(3)
   logical :: valid

   ! Without lookup every linked cell examines all translations
   grid%single = .false.
   grid%trlist = [(itr, itr = 1, size(trans, 2))]
   grid%trst = 1
   grid%trfin = size(trans, 2)

   valid = lookup .and. any(grid%direct)
   if (valid) then
      allocate(ishift(3, size(trans, 2)))
      do itr = 1, size(trans, 2)
         rshift = matmul(lat_inv, trans(:, itr))
         ishift(:, itr) = nint(rshift)
         ! Only integer shifts along the periodic directions can be looked up
         valid = valid .and. all(abs(rshift - ishift(:, itr)) <= shift_tol) &
            & .and. all(grid%pbc .or. ishift(:, itr) == 0)
         where (.not. grid%direct) ishift(:, itr) = 0
      end do
   end if

   if (.not. valid) then
      grid%direct(:) = .false.
      return
   end if

   ! Shifts beyond the adjacent cells are outside the cutoff and left out
   ntr = 0
   do k = -1, 1
      do j = -1, 1
         do i = -1, 1
            grid%trst(i, j, k) = ntr + 1
            do itr = 1, size(trans, 2)
               if (any(ishift(:, itr) /= [i, j, k])) cycle
               ntr = ntr + 1
               grid%trlist(ntr) = itr
            end do
            grid%trfin(i, j, k) = ntr
         end do
      end do
   end do
   grid%trlist = grid%trlist(:ntr)

   grid%single = all(grid%direct .or. .not. grid%pbc) &
      & .and. all(grid%trfin <= grid%trst)

end subroutine build_shift_map

!> Computes linked cell grid
subroutine compute_grid(mol, cutoff, grid, det, lat_inv, cell_w, origin)

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Interaction cutoff radius
   real(wp), intent(in) :: cutoff

   !> Linked cell grid type
   type(grid_type), intent(out) :: grid

   !> Determinant (Volume) of the grid basis
   real(wp), intent(out) :: det

   !> Inverse of the grid basis, zero for a molecular system
   real(wp), intent(out), optional :: lat_inv(3, 3)

   !> Perpendicular width of each grid cell
   real(wp), intent(out), optional :: cell_w(3)

   !> Origin of the grid, fractional coordinates are taken relative to it
   real(wp), intent(out), optional :: origin(3)

   integer :: i, k, ndim, p_axes(3)
   real(wp) :: height(3), normal(3), grid_basis(3, 3), grid_origin(3)
   real(wp) :: min_xyz(3), max_xyz(3), dir(3, 2), axis(3), unit(3)
   real(wp) :: lower, upper

   call get_periodic_axes(mol%periodic, ndim, p_axes)

   grid%pbc(:) = .false.
   grid%pbc(p_axes(:ndim)) = .true.
   grid%periodic = ndim > 0

   grid_origin(:) = 0.0_wp
   if (present(lat_inv)) lat_inv = 0.0_wp

   if (ndim == 0) then
      ! Molecule: construct a Cartesian grid enclosing all atoms
      min_xyz = minval(mol%xyz, dim=2) - buffer
      max_xyz = maxval(mol%xyz, dim=2) + buffer

      grid_origin = min_xyz

      ! Number of cells: must be at least 1, and cell width >= cutoff
      grid%n_xyz = max(1, floor((max_xyz - min_xyz) / (cutoff + tiny(1.0_wp))))

      if (present(cell_w)) then
         cell_w = (max_xyz - min_xyz) / (real(grid%n_xyz, wp) + tiny(1.0_wp)) &
            & + tiny(1.0_wp)
      end if

      det = product(max_xyz - min_xyz)
   else
      ! Periodic: the physical lattice is the grid basis
      grid_basis = mol%lattice

      select case (ndim)
      case (1)
         ! Wire: construct two directions perpendicular to the periodic axis
         axis = grid_basis(:, p_axes(1)) / norm2(grid_basis(:, p_axes(1)))

         ! Choose a Cartesian axis that is not parallel to the wire
         unit(:) = 0.0_wp
         unit(minloc(abs(axis), dim=1)) = 1.0_wp

         dir(:, 1) = crossprod(axis, unit)
         dir(:, 1) = dir(:, 1) / norm2(dir(:, 1))

         dir(:, 2) = crossprod(axis, dir(:, 1))

      case (2)
         ! Slab: construct the normal to the periodic plane
         dir(:, 1) = crossprod(grid_basis(:, p_axes(1)), grid_basis(:, p_axes(2)))
         dir(:, 1) = dir(:, 1) / norm2(dir(:, 1))

      case default
         ! Fully periodic: the basis is already complete

      end select

      ! Replace the nonperiodic basis vectors with the atomic extent along them
      k = 0
      do i = 1, 3
         if (grid%pbc(i)) cycle
         k = k + 1

         lower = minval(matmul(dir(:, k), mol%xyz)) - buffer
         upper = maxval(matmul(dir(:, k), mol%xyz)) + buffer

         ! Artificial grid vector, the origin is shifted to the lower bound
         grid_basis(:, i) = (upper - lower) * dir(:, k)
         grid_origin = grid_origin + lower * dir(:, k)
      end do

      det = matdet_3x3(grid_basis)

      if (present(lat_inv)) lat_inv = matinv_3x3(grid_basis)

      ! Height along a_i is the volume over the area of the opposite face,
      ! at least one linked cell per direction with a height >= cutoff
      do i = 1, 3
         normal = crossprod(grid_basis(:, mod(i, 3) + 1), &
            & grid_basis(:, mod(i + 1, 3) + 1))
         height(i) = abs(det) / norm2(normal)
         grid%n_xyz(i) = max(1, floor(height(i) / (cutoff + tiny(1.0_wp))))
      end do

      if (present(cell_w)) cell_w = height / real(grid%n_xyz, wp)
   end if

   grid%ncell = product(grid%n_xyz)

   if (present(origin)) origin = grid_origin

end subroutine compute_grid

!> Build a linked cell list. Returns the chain-ordered lists 'head' and 'nxt'.
subroutine get_linked_cell(mol, n_xyz, head, nxt, lat_inv, cell_w)
   !> Stucture type
   type(structure_type), intent(in) :: mol

   !> Number of linked cells along the x, y, and z directions
   integer, intent(in) :: n_xyz(3)

   !> Flattened cell-to-atom chain heads list
   integer, intent(out) :: head(:)

   !> Next atom in each linked-cell chain, indexed by atom
   integer, intent(out) :: nxt(:)

   !> Inverse of the lattice matrix
   real(wp), intent(in), optional :: lat_inv(3, 3)

   !> Width of each grid cell
   real(wp), intent(in), optional :: cell_w(3)

   integer :: iat, ix, iy, iz, ic
   real(wp) :: fract(3), min_xyz(3)

   head = 0

   if (any(mol%periodic) .and. present(lat_inv)) then
      !$omp parallel do default(none) &
      !$omp private(iat, fract, ix, iy, iz, ic) &
      !$omp shared(head, nxt, n_xyz, lat_inv, mol)
      do iat = 1, mol%nat
         fract(:) = matmul(lat_inv, mol%xyz(:, iat))
         fract(:) = fract(:) - floor(fract(:))

         ix = min(n_xyz(1), max(1, int(fract(1) * n_xyz(1)) + 1))
         iy = min(n_xyz(2), max(1, int(fract(2) * n_xyz(2)) + 1))
         iz = min(n_xyz(3), max(1, int(fract(3) * n_xyz(3)) + 1))

         ic = ix + n_xyz(1)*(iy-1) + n_xyz(1)*n_xyz(2)*(iz-1)

         !$omp atomic capture
         nxt(iat) = head(ic)
         head(ic) = iat
         !$omp end atomic
      end do
      !$omp end parallel do
   else if (present(cell_w)) then
      min_xyz = minval(mol%xyz, dim=2) - buffer

      !$omp parallel do default(none) &
      !$omp private(iat, ix, iy, iz, ic) &
      !$omp shared(head, nxt, n_xyz, cell_w, mol, min_xyz)
      do iat = 1, mol%nat
         ix = min(n_xyz(1), &
            & max(1, int((mol%xyz(1, iat) - min_xyz(1))/cell_w(1)) + 1))
         iy = min(n_xyz(2), &
            & max(1, int((mol%xyz(2, iat) - min_xyz(2))/cell_w(2)) + 1))
         iz = min(n_xyz(3), &
            & max(1, int((mol%xyz(3, iat) - min_xyz(3))/cell_w(3)) + 1))

         ic = ix + n_xyz(1)*(iy-1) + n_xyz(1)*n_xyz(2)*(iz-1)

         !$omp atomic capture
         nxt(iat) = head(ic)
         head(ic) = iat
         !$omp end atomic

      end do
      !$omp end parallel do
   end if

end subroutine get_linked_cell

end module mctc_csrlist_type

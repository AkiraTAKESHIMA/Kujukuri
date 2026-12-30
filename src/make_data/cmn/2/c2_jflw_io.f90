module c2_jflw_io
  use lib_const
  use lib_base
  use lib_io
  use lib_array
  use c1_const
  use c1_util
  use c2_jflw_const
  use c2_jflw_grid, only: &
    xy_to_gxy , &
    gxy_to_xy , &
    gx_of_x   , &
    gy_of_y   , &
    gxs_of_lon, &
    gxe_of_lon, &
    gys_of_lat, &
    gye_of_lat
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: tilename
  public :: get_tile_index
  public :: intId
  public :: strId

  public :: read_basin_domain_from_all
  public :: read_basin_domain_from_each
  public :: write_basin_domain_for_each

  public :: read_map_from_tile
  public :: read_basin_map_from_tile

  public :: get_f_map_tile
  public :: get_f_lst_tile
  public :: get_f_map_basin
  public :: get_f_dat_basin
  public :: get_dir_bsnara_tile
  public :: get_f_lst_all
  public :: get_dir_rt
  !-------------------------------------------------------------
  ! Interfaces
  !-------------------------------------------------------------
  interface read_map_from_tile
    module procedure read_map_from_tile__int1
    module procedure read_map_from_tile__int4
    module procedure read_map_from_tile__real
    module procedure read_map_from_tile__dble
  end interface

  interface read_basin_map_from_tile
    module procedure read_basin_map_from_tile__int1
    module procedure read_basin_map_from_tile__int4
    module procedure read_basin_map_from_tile__real
    module procedure read_basin_map_from_tile__dble
  end interface
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c2_jflw_io'
  !-------------------------------------------------------------
  ! Interfaces for intrisic functions
  !-------------------------------------------------------------

  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
character(7) function tilename(tx, ty)
  implicit none
  integer, intent(in) :: tx, ty

  tilename = 'n'//str(int(REGION_NORTH-1)-ty+1,-2)//&
             'e'//str(int(REGION_WEST)+tx-1,-3)
end function tilename
!===============================================================
!
!===============================================================
subroutine get_tile_index(tilename, tx, ty)
  implicit none
  character(*), intent(in) :: tilename
  integer, intent(out) :: tx, ty

  integer :: south, west

  read(tilename(2:3),*) south
  read(tilename(5:7),*) west

  ty = nint(((REGION_NORTH-TILESIZE_LAT) - south) / TILESIZE_LAT) + 1
  tx = nint((west - REGION_WEST) / TILESIZE_LON) + 1
end subroutine get_tile_index
!===============================================================
!
!===============================================================
integer function intId(s) result(i)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'intId'
  character(*), intent(in) :: s

  integer :: ios

  read(s,*,iostat=ios) i

  if( ios /= 0 )then
    call errend(ERROR_CODE__IO, &
      'Failed to convert character to integer: '//str(s), &
      MODNAM, PRCNAM)
  endif
end function intId
!===============================================================
!
!===============================================================
character(DGT_BSNID) function strId(id) result(s)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'strId'
  integer, intent(in) :: id

  if( dgt(id) > DGT_BSNID )then
    call errend(ERROR_CODE__IO, &
      'Failed to convert integer to character: '//str(id), &
      MODNAM, PRCNAM)
  endif

  s = str(id, -DGT_BSNID)
end function strId
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine read_basin_domain_from_all(&
  resl, id, &
  nx, ny, gxs, gxe, gys, gye, &
  west, east, south, north, &
  echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_domain_from_all'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  integer, intent(out) :: nx, ny, gxs, gxe, gys, gye
  real(8), intent(out), optional :: west, east, south, north
  logical, intent(in), optional :: echo

  real(8) :: west_, east_, south_, north_
  logical :: echo_

  integer :: iBasin
  integer :: n, i

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  echo_ = .false.
  if( present(echo) ) echo_ = echo

  f = get_f_lst_tile(resl, 'basin_domain')
  if( echo_ ) call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=get_f_lst_tile(resl, 'basin_domain'), status='old')
  read(un,*)

  do iBasin = 1, intId(id)-1
    read(un,*) c_, n
    read(un,*)
    do i = 1, n
      read(un,*)
    enddo
  enddo

  ! raster range in global index
  read(un,*) c_, n, gxs, gxe, gys, gye
  nx = gxe - gxs + 1
  ny = gye - gys + 1

  ! bbox
  read(un,*) west_, east_, south_, north_
  ! raster ranges in tiles
  do i = 1, n
    read(un,*)
  enddo

  close(un)

  if( present(west) ) west = west_
  if( present(east) ) east = east_
  if( present(south) ) south = south_
  if( present(north) ) north = north_
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_domain_from_all
!===============================================================
!
!===============================================================
subroutine read_basin_domain_from_each(&
  resl, id, &
  nx, ny, gxs, gxe, gys, gye, &
  west, east, south, north, &
  echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_domain_from_each'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: id
  integer     , intent(out) :: nx, ny, gxs, gxe, gys, gye
  real(8)     , intent(out) :: west, east, south, north
  logical, intent(in), optional :: echo

  logical :: echo_

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_
  integer :: n, i

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  echo_ = .false.
  if( present(echo) ) echo_ = echo
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_dat_basin(resl, 'domain', id)
  if( echo_ ) call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, status='old')
  read(un,*) c_, nx
  read(un,*) c_, ny
  read(un,*) c_, gxs, gxe
  read(un,*) c_, gys, gye
  read(un,*) c_, west
  read(un,*) c_, east
  read(un,*) c_, south
  read(un,*) c_, north

  if( resl == RESOLUTION__1SEC )then
    read(un,*) n
    ! raster ranges in tiles
    do i = 1, n
      read(un,*)
    enddo
  endif

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_domain_from_each
!===============================================================
!
!===============================================================
subroutine write_basin_domain_for_each(&
  resl, id, &
  gxs, gxe, gys, gye, &
  west, east, south, north, &
  echo &  
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'write_basin_domain_for_each'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  integer     , intent(in) :: gxs, gxe, gys, gye
  real(8)     , intent(in) :: west, east, south, north
  logical, intent(in), optional :: echo

  logical :: echo_

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( resl == RESOLUTION__1SEC )then
    call logmsg('Need not to make a new file of basin domain.')
    call logret(PRCNAM, MODNAM)
    return
  endif

  echo_ = .false.
  if( present(echo) ) echo_ = echo
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_dat_basin(resl, 'domain', id)
  if( echo_ ) call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')
  write(un,"(a)") 'nx '//str(gxe-gxs+1,DGT_GXY)
  write(un,"(a)") 'ny '//str(gye-gys+1,DGT_GXY)
  write(un,"(a)") 'gx '//str((/gxs,gxe/),DGT_GXY)
  write(un,"(a)") 'gy '//str((/gys,gye/),DGT_GXY)
  write(un,"(a)") 'west  '//str(west ,'f20.15')
  write(un,"(a)") 'east  '//str(east ,'f20.15')
  write(un,"(a)") 'south '//str(south,'f20.15')
  write(un,"(a)") 'north '//str(north,'f20.15')
  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine write_basin_domain_for_each
!===============================================================
!
!===============================================================
subroutine read_map_from_tile__int1(&
  resl, var, dtype, miss, gxs, gys, &
  dat, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_map_from_tile__int1'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer(1)  , intent(in)  :: miss
  integer     , intent(in)  :: gxs, gys
  integer(1)  , intent(out) :: dat(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer :: gxe, gye
  integer :: txs, txe, tys, tye
  integer :: xs, xe, ys, ye
  integer :: itx, ity
  integer :: xs_this, xe_this, ys_this, ye_this
  integer :: gxs_this, gxe_this, gys_this, gye_this
  character(CLEN_PATH) :: f

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  gxe = gxs + size(dat,1) - 1
  gye = gys + size(dat,2) - 1

  call gxy_to_xy(gxs, gys, txs, xs, tys, ys)
  call gxy_to_xy(gxe, gye, txe, xe, tye, ye)

  dat(:,:) = miss
  do ity = tys, tye
    ys_this = 1
    ye_this = MY
    if( ity == tys ) ys_this = ys
    if( ity == tye ) ye_this = ye
    gys_this = gy_of_y(ity, ys_this)
    gye_this = gy_of_y(ity, ye_this)
    do itx = txs, txe
      xs_this = 1
      xe_this = MX
      if( itx == txs ) xs_this = xs
      if( itx == txe ) xe_this = xe
      gxs_this = gx_of_x(itx, xs_this)
      gxe_this = gx_of_x(itx, xe_this)

      f = get_f_map_tile(resl, var, itx, ity, opt_var_)
      if( .not. file_exists(f) ) cycle

      if( echo_ ) call logmsg('Reading '//dataPath(f))
      call rbin(&
        dat(gxs_this:gxe_this,gys_this:gye_this), f, &
        dtype, sz=int((/MX,MY/),8), lb=int((/xs_this,ys_this/),8) &
      )
    enddo  ! itx/
  enddo  ! ity/
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_map_from_tile__int1
!===============================================================
!
!===============================================================
subroutine read_map_from_tile__int4(&
  resl, var, dtype, miss, gxs, gys, &
  dat, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_map_from_tile__int4'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer(4)  , intent(in)  :: miss
  integer     , intent(in)  :: gxs, gys
  integer(4)  , intent(out) :: dat(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer :: gxe, gye
  integer :: txs, txe, tys, tye
  integer :: xs, xe, ys, ye
  integer :: itx, ity
  integer :: xs_this, xe_this, ys_this, ye_this
  integer :: gxs_this, gxe_this, gys_this, gye_this
  character(CLEN_PATH) :: f

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  gxe = gxs + size(dat,1) - 1
  gye = gys + size(dat,2) - 1

  call gxy_to_xy(gxs, gys, txs, xs, tys, ys)
  call gxy_to_xy(gxe, gye, txe, xe, tye, ye)

  dat(:,:) = miss
  do ity = tys, tye
    ys_this = 1
    ye_this = MY
    if( ity == tys ) ys_this = ys
    if( ity == tye ) ye_this = ye
    gys_this = gy_of_y(ity, ys_this)
    gye_this = gy_of_y(ity, ye_this)
    do itx = txs, txe
      xs_this = 1
      xe_this = MX
      if( itx == txs ) xs_this = xs
      if( itx == txe ) xe_this = xe
      gxs_this = gx_of_x(itx, xs_this)
      gxe_this = gx_of_x(itx, xe_this)

      f = get_f_map_tile(resl, var, itx, ity, opt_var_)
      if( .not. file_exists(f) ) cycle

      if( echo_ ) call logmsg('Reading '//dataPath(f))
      call rbin(&
        dat(gxs_this:gxe_this,gys_this:gye_this), f, &
        dtype, sz=int((/MX,MY/),8), lb=int((/xs_this,ys_this/),8) &
      )
    enddo  ! itx/
  enddo  ! ity/
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_map_from_tile__int4
!===============================================================
!
!===============================================================
subroutine read_map_from_tile__real(&
  resl, var, dtype, miss, gxs, gys, &
  dat, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_map_from_tile__real'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  real(4)     , intent(in)  :: miss
  integer     , intent(in)  :: gxs, gys
  real(4)     , intent(out) :: dat(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer :: gxe, gye
  integer :: txs, txe, tys, tye
  integer :: xs, xe, ys, ye
  integer :: itx, ity
  integer :: xs_this, xe_this, ys_this, ye_this
  integer :: gxs_this, gxe_this, gys_this, gye_this
  character(CLEN_PATH) :: f

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  gxe = gxs + size(dat,1) - 1
  gye = gys + size(dat,2) - 1

  call gxy_to_xy(gxs, gys, txs, xs, tys, ys)
  call gxy_to_xy(gxe, gye, txe, xe, tye, ye)

  dat(:,:) = miss
  do ity = tys, tye
    ys_this = 1
    ye_this = MY
    if( ity == tys ) ys_this = ys
    if( ity == tye ) ye_this = ye
    gys_this = gy_of_y(ity, ys_this)
    gye_this = gy_of_y(ity, ye_this)
    do itx = txs, txe
      xs_this = 1
      xe_this = MX
      if( itx == txs ) xs_this = xs
      if( itx == txe ) xe_this = xe
      gxs_this = gx_of_x(itx, xs_this)
      gxe_this = gx_of_x(itx, xe_this)

      f = get_f_map_tile(resl, var, itx, ity, opt_var_)
      if( .not. file_exists(f) ) cycle

      if( echo_ ) call logmsg('Reading '//dataPath(f))
      call rbin(&
        dat(gxs_this:gxe_this,gys_this:gye_this), f, &
        dtype, sz=int((/MX,MY/),8), lb=int((/xs_this,ys_this/),8) &
      )
    enddo  ! itx/
  enddo  ! ity/
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_map_from_tile__real
!===============================================================
!
!===============================================================
subroutine read_map_from_tile__dble(&
  resl, var, dtype, miss, gxs, gys, &
  dat, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_map_from_tile__dble'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  real(8)     , intent(in)  :: miss
  integer     , intent(in)  :: gxs, gys
  real(8)     , intent(out) :: dat(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer :: gxe, gye
  integer :: txs, txe, tys, tye
  integer :: xs, xe, ys, ye
  integer :: itx, ity
  integer :: xs_this, xe_this, ys_this, ye_this
  integer :: gxs_this, gxe_this, gys_this, gye_this
  character(CLEN_PATH) :: f

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  gxe = gxs + size(dat,1) - 1
  gye = gys + size(dat,2) - 1

  call gxy_to_xy(gxs, gys, txs, xs, tys, ys)
  call gxy_to_xy(gxe, gye, txe, xe, tye, ye)

  dat(:,:) = miss
  do ity = tys, tye
    ys_this = 1
    ye_this = MY
    if( ity == tys ) ys_this = ys
    if( ity == tye ) ye_this = ye
    gys_this = gy_of_y(ity, ys_this)
    gye_this = gy_of_y(ity, ye_this)
    do itx = txs, txe
      xs_this = 1
      xe_this = MX
      if( itx == txs ) xs_this = xs
      if( itx == txe ) xe_this = xe
      gxs_this = gx_of_x(itx, xs_this)
      gxe_this = gx_of_x(itx, xe_this)

      f = get_f_map_tile(resl, var, itx, ity, opt_var_)
      if( .not. file_exists(f) ) cycle

      if( echo_ ) call logmsg('Reading '//dataPath(f))
      call rbin(&
        dat(gxs_this:gxe_this,gys_this:gye_this), f, &
        dtype, sz=int((/MX,MY/),8), lb=int((/xs_this,ys_this/),8) &
      )
    enddo  ! itx/
  enddo  ! ity/
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_map_from_tile__dble
!===============================================================
!
!===============================================================
subroutine read_basin_map_from_tile__int1(&
  resl, id, var, dtype, gxs, gys, miss, &
  dat, &
  bsn, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_map_from_tile__int1'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: id
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer     , intent(in)  :: gxs, gys
  integer(1)  , intent(in)  :: miss
  integer(1)  , intent(out) :: dat(gxs:,gys:)
  integer(4)  , intent(in), optional :: bsn(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer(1) :: undef
  integer :: tx, ty
  integer :: xs, xe, ys, ye
  integer :: lgxs, lgxe, lgys, lgye
  integer :: n, i
  integer :: id_
  character :: c_

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  undef = miss - 1_1
  dat(:,:) = undef

  open(newunit=un, file=get_f_lst_tile(resl, 'basin_domain'), status='old')
  read(un,*)
  do id_ = 1, intId(id)-1
    read(un,*) c_, n
    read(un,*)  ! bbox
    do i = 1, n
      read(un,*)
    enddo
  enddo
  read(un,*) c_, n
  read(un,*)  ! bbox
  do i = 1, n
    read(un,*) c_, tx, ty, xs, xe, ys, ye
    call xy_to_gxy(tx, ty, xs, ys, lgxs, lgys)
    call xy_to_gxy(tx, ty, xe, ye, lgxe, lgye)

    if( any(dat(lgxs:lgxe,lgys:lgye) /= undef) )then
      call errend(ERROR_CODE__CONDITION, 'Data are overlapping.')
    endif

    f = get_f_map_tile(resl, var, tx, ty, opt_var_)
    if( echo_ ) call logmsg('Reading '//dataPath(f))
    call rbin(&
      dat(lgxs:lgxe,lgys:lgye), f, &
      dtype, sz=int((/MX,MY/),8), lb=int((/xs,ys/),8) &
    )
  enddo  ! i/
  close(un)

  if( present(bsn) )then
    where( bsn /= intId(id) ) dat = miss
  else
    where( dat == undef ) dat = miss
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_map_from_tile__int1
!===============================================================
!
!===============================================================
subroutine read_basin_map_from_tile__int4(&
  resl, id, var, dtype, gxs, gys, miss, &
  dat, &
  bsn, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_map_from_tile__int4'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: id
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer     , intent(in)  :: gxs, gys
  integer(4)  , intent(in)  :: miss
  integer(4)  , intent(out) :: dat(gxs:,gys:)
  integer(4)  , intent(in), optional :: bsn(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  integer(4) :: undef
  integer :: tx, ty
  integer :: xs, xe, ys, ye
  integer :: lgxs, lgxe, lgys, lgye
  integer :: n, i
  integer :: id_
  character :: c_

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  undef = miss - 1
  dat(:,:) = undef

  open(newunit=un, file=get_f_lst_tile(resl, 'basin_domain'), status='old')
  read(un,*)
  do id_ = 1, intId(id)-1
    read(un,*) c_, n
    read(un,*)  ! bbox
    do i = 1, n
      read(un,*)
    enddo
  enddo
  read(un,*) c_, n
  read(un,*)  ! bbox
  do i = 1, n
    read(un,*) c_, tx, ty, xs, xe, ys, ye
    call xy_to_gxy(tx, ty, xs, ys, lgxs, lgys)
    call xy_to_gxy(tx, ty, xe, ye, lgxe, lgye)

    if( any(dat(lgxs:lgxe,lgys:lgye) /= undef) )then
      call errend(ERROR_CODE__CONDITION, 'Data are overlapping.')
    endif

    f = get_f_map_tile(resl, var, tx, ty, opt_var_)
    if( echo_ ) call logmsg('Reading '//dataPath(f))
    call rbin(&
      dat(lgxs:lgxe,lgys:lgye), f, &
      dtype, sz=int((/MX,MY/),8), lb=int((/xs,ys/),8) &
    )
  enddo  ! i/
  close(un)

  if( present(bsn) )then
    where( bsn /= intId(id) ) dat = miss
  else
    where( dat == undef ) dat = miss
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_map_from_tile__int4
!===============================================================
!
!===============================================================
subroutine read_basin_map_from_tile__real(&
  resl, id, var, dtype, gxs, gys, miss, &
  dat, &
  bsn, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_map_from_tile__real'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: id
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer     , intent(in)  :: gxs, gys
  real(4)     , intent(in)  :: miss
  real(4)     , intent(out) :: dat(gxs:,gys:)
  integer(4)  , intent(in), optional :: bsn(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  real(4) :: undef
  integer :: tx, ty
  integer :: xs, xe, ys, ye
  integer :: lgxs, lgxe, lgys, lgye
  integer :: n, i
  integer :: id_
  character :: c_

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  undef = miss - 1.0
  dat(:,:) = undef

  open(newunit=un, file=get_f_lst_tile(resl, 'basin_domain'), status='old')
  read(un,*)
  do id_ = 1, intId(id)-1
    read(un,*) c_, n
    read(un,*)  ! bbox
    do i = 1, n
      read(un,*)
    enddo
  enddo
  read(un,*) c_, n
  read(un,*)  ! bbox
  do i = 1, n
    read(un,*) c_, tx, ty, xs, xe, ys, ye
    call xy_to_gxy(tx, ty, xs, ys, lgxs, lgys)
    call xy_to_gxy(tx, ty, xe, ye, lgxe, lgye)

    if( any(dat(lgxs:lgxe,lgys:lgye) /= undef) )then
      call errend(ERROR_CODE__CONDITION, 'Data are overlapping.')
    endif

    f = get_f_map_tile(resl, var, tx, ty, opt_var_)
    if( echo_ ) call logmsg('Reading '//dataPath(f))
    call rbin(&
      dat(lgxs:lgxe,lgys:lgye), f, &
      dtype, sz=int((/MX,MY/),8), lb=int((/xs,ys/),8) &
    )
  enddo  ! i/
  close(un)

  if( present(bsn) )then
    where( bsn /= intId(id) ) dat = miss
  else
    where( dat == undef ) dat = miss
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_map_from_tile__real
!===============================================================
!
!===============================================================
subroutine read_basin_map_from_tile__dble(&
  resl, id, var, dtype, gxs, gys, miss, &
  dat, &
  bsn, &
  opt_var, echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_basin_map_from_tile__dble'
  character(*), intent(in)  :: resl
  character(*), intent(in)  :: id
  character(*), intent(in)  :: var
  character(*), intent(in)  :: dtype
  integer     , intent(in)  :: gxs, gys
  real(8)     , intent(in)  :: miss
  real(8)     , intent(out) :: dat(gxs:,gys:)
  integer(4)  , intent(in), optional :: bsn(gxs:,gys:)
  character(*), intent(in), optional :: opt_var
  logical, intent(in), optional :: echo

  character(CLEN_PATH) :: opt_var_
  logical :: echo_

  real(4) :: undef
  integer :: tx, ty
  integer :: xs, xe, ys, ye
  integer :: lgxs, lgxe, lgys, lgye
  integer :: n, i
  integer :: id_
  character :: c_

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  echo_ = .false.
  if( present(opt_var) ) opt_var_ = opt_var
  if( present(echo) ) echo_ = echo

  undef = miss - 1.d0
  dat(:,:) = undef

  open(newunit=un, file=get_f_lst_tile(resl, 'basin_domain'), status='old')
  read(un,*)
  do id_ = 1, intId(id)-1
    read(un,*) c_, n
    read(un,*)  ! bbox
    do i = 1, n
      read(un,*)
    enddo
  enddo
  read(un,*) c_, n
  read(un,*)  ! bbox
  do i = 1, n
    read(un,*) c_, tx, ty, xs, xe, ys, ye
    call xy_to_gxy(tx, ty, xs, ys, lgxs, lgys)
    call xy_to_gxy(tx, ty, xe, ye, lgxe, lgye)

    if( any(dat(lgxs:lgxe,lgys:lgye) /= undef) )then
      call errend(ERROR_CODE__CONDITION, 'Data are overlapping.')
    endif

    f = get_f_map_tile(resl, var, tx, ty, opt_var_)
    if( echo_ ) call logmsg('Reading '//dataPath(f))
    call rbin(&
      dat(lgxs:lgxe,lgys:lgye), f, &
      dtype, sz=int((/MX,MY/),8), lb=int((/xs,ys/),8) &
    )
  enddo  ! i/
  close(un)

  if( present(bsn) )then
    where( bsn /= intId(id) ) dat = miss
  else
    where( dat == undef ) dat = miss
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_basin_map_from_tile__dble
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_map_tile(&
  resl, var, tx, ty, opt_var &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_map_tile'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var
  integer     , intent(in), optional :: tx, ty
  character(*), intent(in), optional :: opt_var

  character(CLEN_PATH) :: opt_var_

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  opt_var_ = ''
  if( present(opt_var) ) opt_var_ = opt_var
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( var )

  case( 'dir', &
        'elv', &
        'upg', &
        'upa', &
        'wth' )

    ! original 
    if( resl == RESOLUTION__1SEC .and. opt_var_ == '' )then
      f = joinpath(DIR_ORG, var, tilename(tx,ty)//'_'//trim(var)//'.bin')

    ! products
    else
      f = joinpath(DIR_TILED, resl, trim(var)//trim(opt_var_), tilename(tx,ty)//'.bin')
    endif
  
  case( 'bsn_parts'     , &
        'bsn_tmp'       , &
        'bsn'           , &
        'bsn_final_lres', &
        'Jaccard'       , &
        'landuse'       )
    f = joinpath(DIR_TILED, resl, var, tilename(tx,ty)//'.bin')

  case( 'Jaccard_lres' )
    f = joinpath(DIR_TILED, resl, 'Jaccard', 'lres.bin')

  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_map_tile
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_tile(&
  resl, var, tx, ty &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_tile'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var
  integer     , intent(in), optional :: tx, ty

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( var )

  case( 'rivend'   , &
        'rivend_id', &
        'source'   , &
        'upper' )
    f = joinpath(DIR_TILED, resl, var, tilename(tx,ty)//'.txt')

  case( 'basin_domain' )
    if( present(tx) )then
      f = joinpath(DIR_TILED, resl, var, tilename(tx,ty)//'.txt')
    else
      f = joinpath(DIR_TILED, resl, var, 'all.txt')
    endif

  case( 'id_all', &
        'id_area' )
    f = joinpath(DIR_TILED, resl, trim(var)//'.txt')

  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_lst_tile
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_map_basin(&
  resl, var, bsnId, dir, opt_var &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_map_basin'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var
  character(*), intent(in) :: bsnId
  character(*), intent(in), optional :: dir
  character(*), intent(in), optional :: opt_var

  character(CLEN_PATH) :: dir_
  character(CLEN_PATH) :: opt_var_

  dir_ = ''
  opt_var_ = ''
  if( present(dir) ) dir_ = dir
  if( present(opt_var) ) opt_var_ = opt_var

  f = joinpath(DIR_BASIN, resl, dir_, trim(var)//trim(opt_var_), str(bsnId)//'.bin')
end function get_f_map_basin
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_dat_basin(&
  resl, var, id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_dat_basin'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var
  character(*), intent(in) :: id

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( var )

  case( 'domain'      , &
        'river'       , &
        'channel'     , &
        'obs'         , &
        'channel_topo', &
        'riv_plt'     )
    f = joinpath(DIR_BASIN, resl, var, trim(id)//'.txt')

  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var), &
                MODNAM, PRCNAM)
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_dat_basin
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_dir_bsnara_tile(&
  tx, ty &
) result(res)
  implicit none
  integer, intent(in) :: tx, ty

  res = joinpath(DIR_TILED, 'bsnara', tilename(tx,ty))
end function get_dir_bsnara_tile
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_all(&
  resl, var &
) result(res)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_all'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( var )

  case( 'Jaccard' )
    res = joinpath(DIR_ALL, resl, trim(var)//'.txt')

  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_lst_all
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_dir_rt(&
  resl_src, resl_tgt &
) result(res)
  implicit none
  character(*), intent(in) :: resl_src, resl_tgt

  res = joinpath(DIR_TILED, resl_tgt, 'rt_from_jflw-'//str(resl_src))
end function get_dir_rt
!===============================================================
!
!===============================================================
end module c2_jflw_io

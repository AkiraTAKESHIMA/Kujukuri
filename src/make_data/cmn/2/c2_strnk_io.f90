module c2_strnk_io
  use lib_const
  use lib_base
  use lib_log
  use lib_io
  use c1_util
  use c2_strnk_const
  use c2_strnk_type
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: region_idx2str
  public :: region_str2idx

  public :: read_strrank_all
  public :: show_strrank_all

  public :: read_network
  public :: read_network_size
  public :: write_network

  public :: write_network_mesh_domain
  public :: read_network_mesh_domain

  public :: write_network_meshisct
  public :: read_network_meshisct

  public :: get_f_stream_shp
  public :: get_f_stream_dbf
  public :: get_f_rivernode_shp
  public :: get_f_rivernode_dbf
  public :: get_f_lst_tiled_idx
  public :: get_f_lst_tiled_id
  public :: get_f_lst_tmp_networks
  public :: get_f_lst_tmp_networks_separation
  public :: get_f_tmp_networks_fmt
  public :: get_f_tmp_network_entity
  public :: get_f_tmp_network_channel
  public :: get_f_tmp_network_separation
  public :: get_f_lst_networks_channel
  public :: get_f_lst_networks_mesh
  public :: get_f_network_channel
  public :: get_f_network_meshisct
  public :: get_f_network_mesh
  public :: get_f_network_channelscale
  public :: get_f_network_crosssection
  public :: get_f_model_network
  public :: get_f_model_crosssection
  public :: get_f_entdown
  public :: get_f_isct_basin
  public :: get_f_eval_basin
  public :: get_f_lst_eval_basin
  public :: get_f_isct_wsys
  public :: get_f_incons_isct_wsys

  public :: slonlat
  public :: sBBox
  !-------------------------------------------------------------
  ! Public module variables
  !-------------------------------------------------------------
  character(8), parameter :: WFMT_LON = 'f12.7'
  character(8), parameter :: WFMT_LAT = 'f11.7'
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c2_strnk_io'
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
function region_idx2str(i) result(res)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'region_idx2str'
  integer, intent(in) :: i
  character(:), allocatable :: res

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  allocate(character(1) :: res)

  selectcase( i )
  case( 0 )
    res = trim(REGION__ALL)
  case( 1 )
    res = trim(REGION__HOKKAIDO)
  case( 2 )
    res = trim(REGION__HONSHU)
  case( 3 )
    res = trim(REGION__SHIKOKU)
  case( 4 )
    res = trim(REGION__KYUSHU)
  case( 5 )
    res = trim(REGION__OKINAWA)
  case default
    call errend(ERROR_CODE__VALUE, 'i == '//str(i))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function region_idx2str
!===============================================================
!
!===============================================================
integer function region_str2idx(s) result(res)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'region_str2idx'
  character(*), intent(in) :: s

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( s )
  case( REGION__ALL )
    res = 0
  case( REGION__HOKKAIDO )
    res = 1
  case( REGION__HONSHU )
    res = 2
  case( REGION__SHIKOKU )
    res = 3
  case( REGION__KYUSHU )
    res = 4
  case( REGION__OKINAWA )
    res = 5
  case default
    call errend(ERROR_CODE__VALUE, 's == '//str(s))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function region_str2idx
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
subroutine read_strrank_all(wsCode, shp)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_strrank_all'
  character(*), intent(in) :: wsCode
  type(shp_)  , intent(out) :: shp

  character(CLEN_PATH) :: f_str

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f_str = joinpath(DIR_PRD, 'StrRank', wsCode, 'Stream.shp')
  call logmsg('Reading '//dataPath(f_str))
  call traperr( shp_open(f_str) )
  call traperr( shp_get_all(shp) )
  call traperr( shp_close() )
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_strrank_all
!===============================================================
!
!===============================================================
subroutine show_strrank_all(s)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'show_strrank_all'
  type(shp_), intent(in) :: s

  type(shp_entity_), pointer :: ent
  type(shp_part_), pointer :: part
  integer :: iEnt, iPart
  character(CLEN_WFMT), parameter :: WFMT_LONLAT = 'f12.7'

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do iEnt = 1, s%nEntity
    if( s%nEntity > 7 .and. iEnt > 3 .and. iEnt < s%nEntity-2 )then
      if( iEnt == 4 )then
        call logmsg('...')
      endif
      cycle
    endif

    ent => s%entity(iEnt)
    call logmsg('Entity '//str(iEnt)//': nPart='//str(ent%nPart))
    call setlog('+x2')
    do iPart = 1, ent%nPart
      part => ent%part(iPart)
      call logmsg('Part '//str(iPart)//': nPoint='//str(part%nPoint))
      if( part%nPoint > 7 )then
        call logmsg('  lon '//str(part%x(:3),WFMT_LONLAT,', ')//&
                   ', ..., '//str(part%x(part%nPoint-2:),WFMT_LONLAT,', '))
        call logmsg('  lat '//str(part%y(:3),WFMT_LONLAT,', ')//&
                   ', ..., '//str(part%y(part%nPoint-2:),WFMT_LONLAT,', '))
      else
        call logmsg(str(part%x,WFMT_LONLAT,', '))
        call logmsg('  lon '//str(part%x,WFMT_LONLAT,', '))
        call logmsg('  lat '//str(part%y,WFMT_LONLAT,', '))
      endif
    enddo  ! iPart/
    call setlog('-x2')
  enddo  ! iEnt/
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine show_strrank_all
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
subroutine read_network(nwk, info)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_network'
  type(cmn_network_), intent(inout) :: nwk
  integer, intent(out) :: info

  type(cmn_watsys_), pointer :: wsys
  type(cmn_channel_), pointer :: ch
  type(cmn_node_), pointer :: node
  type(cmn_nwknode_), pointer :: nwknode
  integer :: jWsys
  integer :: jCh
  integer :: jNode, iNode
  integer :: clen_wsCode, clen_rvCode, clen_rvName

  character(CLEN_PATH) :: f
  integer :: un

  info = 0
  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( .not. allocated(nwk%id) )then
    call errend(ERROR_CODE__CONDITION, 'ID of the network is undefined.')
  endif

  f = get_f_network_channel(nwk%id, 'sbin')
  if( .not. file_exists(f) )then
    info = -1
    call logmsg('File not found: '//str(f))
    call logret(PRCNAM, MODNAM)
    return
  endif

  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')

  read(un) nwk%nWsys
  read(un) nwk%nCh
  read(un) nwk%nNode

  allocate(nwk%wsys_(nwk%nWsys))
  allocate(nwk%channel_(nwk%nCh))
  allocate(nwk%node_(nwk%nNode))

  read(un) clen_wsCode
  do jWsys = 1, nwk%nWsys
    wsys => nwk%wsys_(jWsys)
    allocate(character(clen_wsCode) :: wsys%wsCode)
    read(un) wsys%wsCode, wsys%leng
  enddo

  do jCh = 1, nwk%nCh
    ch => nwk%channel_(jCh)

    read(un) clen_wsCode, clen_rvCode, clen_rvName
    allocate(character(clen_wsCode) :: ch%wsCode)
    allocate(character(clen_rvCode) :: ch%rvCode)
    allocate(character(clen_rvName) :: ch%rvName)
    read(un) ch%wsCode
    read(un) ch%rvCode
    read(un) ch%rvName

    read(un) ch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    read(un) ch%lon(:)
    read(un) ch%lat(:)

    read(un) ch%leng

    allocate(ch%node_(2))
    ch%node_(1)%lon = ch%lon(1)
    ch%node_(1)%lat = ch%lat(1)
    ch%node_(2)%lon = ch%lon(ch%n)
    ch%node_(2)%lat = ch%lat(ch%n)
    do jNode = 1, 2
      node => ch%node_(jNode)
      read(un) node%iNode, node%typ, node%elv, &
               node%downleng, node%iNode_down
    enddo  ! jNode/
  enddo  ! jCh/

  do iNode = 1, nwk%nNode
    nwknode => nwk%node_(iNode)
    read(un) nwknode%lon, nwknode%lat
    read(un) nwknode%typ, nwknode%elv, nwknode%downleng, &
             nwknode%iNode_down, nwknode%jCh_down

    read(un) nwknode%nCh
    allocate(nwknode%jCh(nwknode%nCh))
    allocate(nwknode%jNode(nwknode%nCh))
    allocate(nwknode%iNode(nwknode%nCh))
    read(un) nwknode%jCh(:)
    read(un) nwknode%jNode(:)
    read(un) nwknode%iNode(:)
  enddo  ! iNode

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_network
!===============================================================
!
!===============================================================
subroutine read_network_size(f, nWsys, nCh, nNode)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_network_size'
  character(*), intent(in) :: f
  integer, intent(out), optional :: nWsys, nCh, nNode

  integer :: nWsys_, nCh_, nNode_
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')

  read(un) nWsys_
  read(un) nCh_
  read(un) nNode_

  close(un)

  if( present(nWsys) ) nWsys = nWsys_
  if( present(nCh) ) nCh = nCh_
  if( present(nNode) ) nNode = nNode_
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_network_size
!===============================================================
!
!===============================================================
subroutine write_network(nwk)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'write_network'
  type(cmn_network_), intent(in) :: nwk

  type(cmn_watsys_), pointer :: wsys
  type(cmn_channel_), pointer :: ch
  type(cmn_node_), pointer :: node
  type(cmn_nwknode_), pointer :: nwknode
  integer :: jWsys
  integer :: jCh
  integer :: jNode, iNode

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_network_channel(nwk%id, 'sbin')
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='replace')

  write(un) nwk%nWsys
  write(un) nwk%nCh
  write(un) nwk%nNode

  write(un) len_trim(nwk%channel_(1)%wsCode)
  do jWsys = 1, nwk%nWsys
    wsys => nwk%wsys_(jWsys)
    write(un) wsys%wsCode, wsys%leng
  enddo

  do jCh = 1, nwk%nCh
    ch => nwk%channel_(jCh)

    write(un) len(ch%wsCode), len(ch%rvCode), len(ch%rvName)
    write(un) ch%wsCode
    write(un) ch%rvCode
    write(un) ch%rvName
    write(un) ch%n
    write(un) ch%lon(:)
    write(un) ch%lat(:)
    write(un) ch%leng
    do jNode = 1, 2
      node => ch%node_(jNode)
      write(un) node%iNode, node%typ, node%elv, &
                node%downleng, node%iNode_down
    enddo  ! jNode
  enddo  ! iiCh

  do iNode = 1, nwk%nNode
    nwknode => nwk%node_(iNode)

    write(un) nwknode%lon, nwknode%lat
    write(un) nwknode%typ, nwknode%elv, nwknode%downleng, &
              nwknode%iNode_down, nwknode%jCh_down
    write(un) nwknode%nCh
    write(un) nwknode%jCh(:)
    write(un) nwknode%jNode(:)
    write(un) nwknode%iNode(:)
  enddo  ! iNode

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine write_network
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
subroutine write_network_mesh_domain(&
  resl, id, &
  nx, ny, gxs, gxe, gys, gye, &
  west, east, south, north, &
  echo &
)
  implicit none
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  integer, intent(in) :: nx, ny
  integer, intent(in) :: gxs, gxe, gys, gye
  real(8), intent(in) :: west, east, south, north
  logical, intent(in), optional :: echo

  logical :: echo_

  character(CLEN_PATH) :: f
  integer :: un

  echo_ = .false.
  if( present(echo) ) echo_ = echo

  f = get_f_network_mesh(resl, 'domain', id)
  if( echo_ ) call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')
  write(un,"(a)") 'nx '//str(nx)
  write(un,"(a)") 'ny '//str(ny)
  write(un,"(a)") 'gx '//str((/gxs,gxe/))
  write(un,"(a)") 'gy '//str((/gys,gye/))
  write(un,"(a)") 'west '//str(west,'f20.15')
  write(un,"(a)") 'east '//str(east,'f20.15')
  write(un,"(a)") 'south '//str(south,'f19.15')
  write(un,"(a)") 'north '//str(north,'f19.15')
  close(un)
end subroutine write_network_mesh_domain
!===============================================================
!
!===============================================================
subroutine read_network_mesh_domain(&
  resl, id, &
  nx, ny, gxs, gxe, gys, gye, &
  west, east, south, north, &
  echo &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_network_mesh_domain'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  integer, intent(out) :: nx, ny
  integer, intent(out) :: gxs, gxe, gys, gye
  real(8), intent(out) :: west, east, south, north
  logical, intent(in), optional :: echo

  logical :: echo_

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  echo_ = .false.
  if( present(echo) ) echo_ = echo

  f = get_f_network_mesh(resl, 'domain', id)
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
  close(un)
end subroutine read_network_mesh_domain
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
subroutine write_network_meshisct(meshType, resl, nwk)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'write_network_meshisct'
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  type(cmn_network_), intent(in), target :: nwk

  type(cmn_meshisct_), pointer :: ci
  integer :: jCh

  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_network_meshisct(meshType, resl, nwk%id)
  call logmsg('Writing '//dataPath(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='replace')
  write(un) nwk%nCh

  do jCh = 1, nwk%nCh
    ci => nwk%channel_(jCh)%meshisct_
    write(un) ci%n
    write(un) ci%gx
    write(un) ci%gy
    write(un) ci%leng
  enddo  ! jCh

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine write_network_meshisct
!===============================================================
!
!===============================================================
subroutine read_network_meshisct(meshType, resl, nwk, info)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_network_meshisct'
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  type(cmn_network_), intent(inout), target :: nwk
  integer, intent(out) :: info

  type(cmn_meshisct_), pointer :: ci
  integer :: jCh, nCh

  character(CLEN_PATH) :: f
  integer :: un

  info = 0
  !call logbgn(PRCNAM, MODNAM, '-p -x2')
  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_network_meshisct(meshType, resl, nwk%id)
  if( .not. file_exists(f) )then
    info = -1
    call logmsg('File not found: '//str(f))
    call logret(PRCNAM, MODNAM)
    return
  endif

  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')
  read(un) nCh
  if( nwk%nCh == 0 )then
    nwk%nCh = nCh
    allocate(nwk%channel_(nwk%nCh))
  else
    if( nCh /= nwk%nCh )then
      call errend(ERROR_CODE__CONDITION, &
        'The number of channels mismatch. Record in the file: '//str(nCh)//&
        ', stored value: '//str(nwk%nCh))
    endif
    if( .not. associated(nwk%channel_) )then
      call errend(ERROR_CODE__CONDITION, &
        'Network data has not been loaded.')
    endif
  endif

  do jCh = 1, nwk%nCh
    ci => nwk%channel_(jCh)%meshisct_
    read(un) ci%n
    allocate(ci%gx(ci%n))
    allocate(ci%gy(ci%n))
    allocate(ci%leng(ci%n))
    read(un) ci%gx
    read(un) ci%gy
    read(un) ci%leng
  enddo  ! jCh

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_network_meshisct
!===============================================================
!
!===============================================================
!
!
!
!
!
!
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_stream_shp(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_stream_shp'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA )
    f = joinpath(DIR_ORG, region, 'StrRank-'//str(region)//'_Stream.shp')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_stream_shp
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_stream_dbf(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_stream_dbf'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA )
    f = joinpath(DIR_ORG, region, 'StrRank-'//str(region)//'_Stream.dbf')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_stream_dbf
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_rivernode_shp(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_rivernode_shp'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA )
    f = joinpath(DIR_ORG, region, 'StrRank-'//str(region)//'_RiverNode.shp')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_rivernode_shp
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_rivernode_dbf(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_rivernode_dbf'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA )
    f = joinpath(DIR_ORG, region, 'StrRank-'//str(region)//'_RiverNode.dbf')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_rivernode_dbf
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_tiled_idx(tileName) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_tiled_idx'
  character(*), intent(in) :: tileName

  f = joinpath(DIR_PRD, 'lst_tiled_idx', trim(tileName)//'.txt')
end function get_f_lst_tiled_idx
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_tiled_id(tileName) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_tiled_id'
  character(*), intent(in) :: tileName

  f = joinpath(DIR_PRD, 'lst_tiled_id', trim(tileName)//'.txt')
end function get_f_lst_tiled_id
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_tmp_networks() result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_tmp_networks'

  f = joinpath(DIR_PRD, 'tmp_network', 'all.txt')
end function get_f_lst_tmp_networks
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_tmp_networks_separation() result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_tmp_networks_separation'

  f = joinpath(DIR_PRD, 'tmp_network_separation', 'all.txt')
end function get_f_lst_tmp_networks_separation
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_tmp_networks_fmt() result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_tmp_networks_fmt'

  f = joinpath(DIR_PRD, 'tmp_network', 'format.txt')
end function get_f_tmp_networks_fmt
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_tmp_network_entity(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_tmp_network_entity'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'tmp_network_entity_node', str(id)//'.txt')
end function get_f_tmp_network_entity
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_tmp_network_channel(id, ext) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_tmp_network_channel'
  character(*), intent(in) :: id
  character(*), intent(in) :: ext

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( ext )
  case( 'sbin', 'json' )
    f = joinpath(DIR_PRD, 'tmp_network_channel', ext, str(id)//'.'//str(ext))
  case default
    call errend(ERROR_CODE__VALUE, 'ext == '//str(ext))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_tmp_network_channel
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_tmp_network_separation(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_separation'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'tmp_network_separation', str(id)//'.txt')
end function get_f_tmp_network_separation
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_networks_channel() result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_networks_channel'

  f = joinpath(DIR_PRD, 'network_channel', 'all.txt')
end function get_f_lst_networks_channel
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_networks_mesh(&
  resl &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_networks_mesh'
  character(*), intent(in) :: resl

  f = joinpath(DIR_PRD, 'network_mesh', resl, 'domain', 'all.txt')
end function get_f_lst_networks_mesh
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_network_channel(id, ext) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_channel'
  character(*), intent(in) :: id
  character(*), intent(in) :: ext

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( ext )
  case( 'sbin', 'json' )
    f = joinpath(DIR_PRD, 'network_channel', ext, str(id)//'.'//str(ext))
  case default
    call errend(ERROR_CODE__VALUE, 'typ == '//str(ext))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_network_channel
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_network_meshisct(&
  meshType, resl, id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_meshisct'
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  if( id == '' )then
    call errend(ERROR_CODE__VALUE, 'id == ""', &
      MODNAM, PRCNAM)
  endif
  f = joinpath(DIR_PRD, 'network_meshisct', meshType, resl, str(id)//'.sbin')
end function get_f_network_meshisct
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_network_mesh(&
  resl, var, id, dir, opt_var &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_mesh'
  character(*), intent(in) :: resl
  character(*), intent(in) :: var
  character(*), intent(in) :: id
  character(*), intent(in), optional :: dir
  character(*), intent(in), optional :: opt_var

  character(CLEN_PATH) :: dir_
  character(CLEN_PATH) :: opt_var_

  logical :: is_ok
  character(3) :: ext

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  dir_ = ''
  opt_var_ = ''
  if( present(dir) ) dir_ = dir
  if( present(opt_var) ) opt_var_ = opt_var

  selectcase( var )
  case( 'domain', 'report' )
    ext = 'txt'
  case( 'rel', 'elv', 'dir', 'upg', 'upa', 'landuse' )
    ext = 'bin'
  case default
    is_ok = .false.
    if( index(var,'_') > 1 )then
      selectcase( var(:index(var,'_')-1) )
      case( 'elv', 'dir', 'upg', 'upa' )
        is_ok = .true.
      endselect
    endif
    if( .not. is_ok )then
      call errend(ERROR_CODE__VALUE, 'var == '//str(var))
    endif
  endselect

  f = joinpath(DIR_PRD, 'network_mesh', resl, dir_, &
               str(var)//str(opt_var_), str(id)//'.'//str(ext))
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_network_mesh
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_network_channelscale(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_channelscale'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'network_channelscale', str(id)//'.bin')
end function get_f_network_channelscale
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_network_crosssection(&
    productName, var, id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_network_crosssection'
  character(*), intent(in) :: productName
  character(*), intent(in) :: var
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'network_crosssection', productName, var, str(id)//'.bin')
end function get_f_network_crosssection
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_network(&
    name, id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_network'
  character(*), intent(in) :: name
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'model_network', name, str(id)//'.txt')
end function get_f_model_network
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_crosssection(&
    name_network, name_crosssection, var, id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_crosssection'
  character(*), intent(in) :: name_network
  character(*), intent(in) :: name_crosssection
  character(*), intent(in) :: var
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'model_crosssection', &
    name_network, name_crosssection, var, str(id)//'.bin')
end function get_f_model_crosssection
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_entdown(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_entdown'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'entdown', str(id)//'.txt')
end function get_f_entdown
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_isct_basin(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_isct_basin'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'isct_basin', str(id)//'.txt')
end function get_f_isct_basin
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_eval_basin(id) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_eval_basin'
  character(*), intent(in) :: id

  f = joinpath(DIR_PRD, 'eval_basin', str(id)//'.json')
end function get_f_eval_basin
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_lst_eval_basin() result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_lst_eval_basin'

  f = joinpath(DIR_PRD, 'eval_basin', 'summary.txt')
end function get_f_lst_eval_basin
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_isct_wsys(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_isct_wsys'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA , &
        REGION__ALL     )
    f = joinpath(DIR_PRD, 'isct_wsys', str(region)//'.txt')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_isct_wsys
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_incons_isct_wsys(region) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_incons_isct_wsys'
  character(*), intent(in) :: region

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  selectcase( region )
  case( REGION__HOKKAIDO, &
        REGION__HONSHU  , &
        REGION__SHIKOKU , &
        REGION__KYUSHU  , &
        REGION__OKINAWA , &
        REGION__ALL     )
    f = joinpath(DIR_PRD, 'incons_isct_wsys', str(region)//'.txt')
  case default
    call errend(ERROR_CODE__VALUE, 'region == '//str(region))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end function get_f_incons_isct_wsys
!===============================================================
!
!===============================================================
end module c2_strnk_io

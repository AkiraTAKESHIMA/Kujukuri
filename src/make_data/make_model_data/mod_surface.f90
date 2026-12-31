module mod_surface
  use lib_const
  use lib_base
  use lib_log
  use lib_util
  use lib_array
  use lib_math
  use lib_io
  use c1_const
  use c1_util
  use c2_nlni_const, only: &
    DGT_WSCODE
  use c2_strnk_const, only: &
    DGT_NWKID
  use c2_strnk_type, only: &
    cmn_meshisct_, &
    cmn_node_    , &
    cmn_channel_ , &
    cmn_watsys_  , &
    cmn_nwknode_ , &
    cmn_network_
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: makeRiverSurface
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'mod_surface'

  type, extends(cmn_meshisct_) :: meshisct_
  end type

  type, extends(cmn_node_) :: node_
    logical :: is_outlet
    integer :: iSec
  end type

  type connection_
    integer :: jCh
    integer :: jNode
    integer :: jSec
    integer :: iSec
    integer :: jEdge
  end type

  type edge_
    real(8) :: pos
    logical :: is_outlet
    real(8) :: lon, lat
    real(8) :: downleng
    integer :: nConn
    type(connection_), pointer :: conn(:)
  end type

  type surface_
    integer :: n
    real(8), pointer :: lon(:), lat(:)
    real(8) :: west, east, south, north
    logical :: lon0  ! pass through lon=0 line
  end type

  type segment_
    !real(8) :: leng
    real(8) :: upa
    real(8) :: width
    type(surface_) :: surface
  end type

  type section_
    integer :: n
    real(8), pointer :: lon(:), lat(:)  !(n)
    type(edge_) :: edge(2)
    !real(8) :: west, east, south, north
    !real(8) :: leng
    type(surface_) :: surface
    integer :: i  ! section index in the network
    integer :: jCh  ! channel index in the network
    integer :: jSec  ! local index in the channel
    integer :: nSeg
    integer, pointer :: jSeg(:) !(nSeg) divisions of segments
    real(8), pointer :: pos0(:), pos1(:) !(nSeg) divisions of segments
    integer, pointer :: iSeg(:)  !(nSeg) index in network
    integer :: iSec_down
    integer :: mSec_bbox_intersect
    integer, pointer :: iSec_bbox_intersect(:)  !(mSec_bbox_intersect)
  end type

  type, extends(cmn_channel_) ::  channel_
    type(node_), pointer :: node(:)  !(2)
    !real(8) :: west, east, south, north
    real(8) :: upa_min, upa_max
    type(surface_) :: surface
    integer :: nSec
    integer, pointer :: iSec(:)  !(nSec) index in network
    integer :: nSeg
    integer, pointer :: iSeg(:)  !(nSeg) index in network
    !type(meshisct_) :: meshisct
  end type

  type, extends(cmn_watsys_) :: watsys_
  end type

  type, extends(cmn_nwknode_) :: nwknode_
  end type

  type, extends(cmn_network_) :: network_
    type(watsys_), pointer :: wsys(:)
    type(channel_), pointer :: channel(:)
    type(nwknode_), pointer :: node(:)
    integer :: nSec
    type(section_), pointer :: section(:)
    integer :: nSeg
    type(segment_), pointer :: segment(:)
    integer :: nx, ny, gxs, gxe, gys, gye
    real(8) :: west, east, south, north
  end type
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  real(8), parameter :: SEGMENT_WIDTH_LLIM = 1.d0  ! [m]

  logical :: debug = .false.
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
subroutine makeRiverSurface(&
  modelNetworkName, crossSectionMethod, meshType, resl, id &
)
  use c2_strnk_io, only: &
    get_f_lst_networks_channel
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeRiverSurface'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionMethod
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  character(DGT_NWKID) :: id_
  integer :: nNwk, jNwk
  character(CLEN_PATH) :: f
  character :: c_
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( id == '' )then
    f = get_f_lst_networks_channel()
    call logmsg('Reading '//dataPath(f))
    open(newunit=un, file=f, status='old')
    read(un,*) c_, nNwk
    read(un,*)
    do jNwk = 1, nNwk
      read(un,*) c_, id_
      call core(id_)
    enddo  ! jNwk/
    close(un)
  else
    call core(id)
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
subroutine core(id)
  implicit none
  character(*), intent(in) :: id

  call logmsg('Network '//str(id))
  call makeRiverSurface__core(&
    modelNetworkName, crossSectionMethod, &
    meshType, resl, &
    id &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine makeRiverSurface
!===============================================================
!
!===============================================================
subroutine makeRiverSurface__core(&
  modelNetworkName, crossSectionMethod, meshType, resl, id &
)
  use c1_obs_params
  use c2_strnk_const
  use c2_strnk_io, only: &
    read_network_mesh_domain, &
    get_f_network_mesh      , &
    get_f_network_meshisct
  use c3_joint_const
  use c3_joint_io, only: &
    get_f_model_network, &
    get_f_model_network_upperarea, &
    get_f_model_envelope_segment, &
    get_f_model_envelope_section
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeRiverSurface__core'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionMethod
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(section_), pointer :: sec
  type(segment_), pointer :: seg
  type(surface_), pointer :: sfc

  integer :: jCh  ! index in network
  integer :: iSec  ! index in network
  integer :: jSec  ! index in channel
  integer :: iSeg  ! index in network
  integer :: jSeg  ! index in section
  integer :: jNode
  integer :: n, i

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  integer :: ndiv_circle = 60
  integer :: ndiv_line = 10 + 1

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  ! Load input data
  !-------------------------------------------------------------
  call logent('Loading input data')

  allocate(character(1) :: nwk%id)
  nwk%id = id

  ! Model network
  !-------------------------------------------------------------
  f = get_f_model_network(modelNetworkName, nwk%id, 'txt')
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, status='old')

  read(un,*) c_, nwk%nCh
  read(un,*) c_, nwk%nSec
  read(un,*) c_, nwk%nSeg
  allocate(nwk%channel(nwk%nCh))
  allocate(nwk%section(nwk%nSec))
  allocate(nwk%segment(nwk%nSeg))

  iSec = 0  ! section index in the network
  iSeg = 0  ! segment index in the network
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    read(un,*) c_, c_, c_, ch%nSec

    allocate(ch%iSec(ch%nSec))

    do jSec = 1, ch%nSec
      call add(iSec)
      ch%iSec(jSec) = iSec
      sec => nwk%section(iSec)

      read(un,*) c_, sec%i  ! = iSec
      read(un,*) c_, sec%jCh, c_, sec%jSec
      read(un,*) c_, sec%edge(:)%is_outlet
      read(un,*) c_, sec%edge(:)%downleng
      read(un,*) c_, sec%iSec_down
      read(un,*) c_, sec%n
      allocate(sec%lon(sec%n))
      allocate(sec%lat(sec%n))
      read(un,*) c_, sec%lon(:)
      read(un,*) c_, sec%lat(:)

      sec%edge(1)%lon = sec%lon(1)
      sec%edge(1)%lat = sec%lat(1)
      sec%edge(2)%lon = sec%lon(sec%n)
      sec%edge(2)%lat = sec%lat(sec%n)

      sec%nSeg = sec%n - 1
      allocate(sec%iSeg(sec%nSeg))

      do jSeg = 1, sec%nSeg
        call add(iSeg)
        sec%iSeg(jSeg) = iSeg
      enddo

      do jNode = 1, 2
        read(un,*) c_, c_, n  ! connections
        do i = 1, n
          read(un,*)
        enddo
      enddo
    enddo  ! iSec
  enddo  ! jCh

  close(un)

  ! Upper area of the segments
  !-------------------------------------------------------------
  f = get_f_model_network_upperarea(modelNetworkName, meshType, resl, id)
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    do jSec = 1, ch%nSec
      sec => nwk%section(ch%iSec(jSec))
      do jSeg = 1, sec%nSeg
        seg => nwk%segment(sec%iSeg(jSeg))
        read(un) seg%upa  ! [km2]
      enddo  ! jSeg
    enddo  ! jSec
  enddo  ! jCh

  close(un)

  call logext()
  !-------------------------------------------------------------
  ! Prep. river width
  !-------------------------------------------------------------
  call logent('Preparing river width')

  call calc_segment_width(nwk, crossSectionMethod)

  call logext()
!stop
  !-------------------------------------------------------------
  ! Make envelope of each segment
  !-------------------------------------------------------------
  call logent('Making envelope of each segment')

  open(newunit=un, file='tmp/surface.txt', status='replace')
  write(un,"(a)") 'sections '//str(nwk%nSec)

  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    write(un,"(a)") 'section#'//str(iSec)//' segments '//str(sec%nSeg)

    do jSeg = 1, sec%nSeg
      seg => nwk%segment(sec%iSeg(jSeg))
      sfc => seg%surface

      call make_segment_envelope(&
        sec%lon(jSeg), sec%lat(jSeg), sec%lon(jSeg+1), sec%lat(jSeg+1), &
        seg%width, ndiv_circle, ndiv_line, &
        sfc &
      )

      write(un,"(a)") 'segment#'//str(jSeg)
      write(un,"(a)") str(sfc%lon,'f20.15',' ')
      write(un,"(a)") str(sfc%lat,'f20.15',' ')
    enddo  ! jSeg
  enddo  ! iSec

  call logext()
  !-------------------------------------------------------------
  ! Make envelope of each section
  !-------------------------------------------------------------
  call logent('Making envelope of each section')

  open(newunit=un, file='tmp/envelope_section.txt', status='replace')

  do iSec = 1, nwk%nSec
  !do iSec = 269, nwk%nSec
    !if( iSec /= 31 ) cycle
    call make_envelope_section(nwk, nwk%section(iSec), un)
  enddo  ! iSec

  close(un)

  f = get_f_model_envelope_section(modelNetworkName, crossSectionMethod, nwk%id)
  call logmsg('Writing '//dataPath(f))
  call mkdir( dirname(f) )
  open(newunit=un, file=f, status='replace')
  write(un,"(a)") '['
  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    write(un,"(2x,a)") '{'
    write(un,"(4x,a)") '"channel_index": '//str(sec%jCh)//','
    write(un,"(4x,a)") '"section_local_index": '//str(sec%jSec)//','
    write(un,"(4x,a)") '"lon": ['//str(sec%surface%lon,'f20.15',',')//'],'
    write(un,"(4x,a)") '"lat": ['//str(sec%surface%lat,'f20.15',',')//']'
    write(un,"(2x,a)") '}'//jsonComma(iSec,nwk%nSec)
  enddo  ! iSec/
  write(un,"(a)") ']'
  close(un)

  call logext()
  !-------------------------------------------------------------
  ! Get BBox of surface
  !-------------------------------------------------------------
  call logent('Getting BBox of each surface')

  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    sfc => sec%surface

    sfc%west = sec%lon(1)
    sfc%east = sec%lon(1)
    sfc%south = sec%lat(1)
    sfc%north = sec%lat(1)
    sfc%lon0 = .false.
    do jSeg = 1, sec%nSeg
      seg => nwk%segment(sec%iSeg(jSeg))
      sfc%west = min(sfc%west, seg%surface%west)
      sfc%east = max(sfc%east, seg%surface%east)
      sfc%south = min(sfc%south, seg%surface%south)
      sfc%north = max(sfc%north, seg%surface%north)
    enddo  ! jSeg
  enddo  ! iSec

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    sfc => ch%surface

    sec => nwk%section(ch%iSec(1))
    sfc%west = sec%lon(1)
    sfc%east = sec%lon(1)
    sfc%south = sec%lat(1)
    sfc%north = sec%lat(1)
    sfc%lon0 = .false.
    do jSec = 1, ch%nSec
      sec => nwk%section(ch%iSec(jSec))
      sfc%west = min(sfc%west, sec%surface%west)
      sfc%east = max(sfc%east, sec%surface%east)
      sfc%south = min(sfc%south, sec%surface%south)
      sfc%north = max(sfc%north, sec%surface%north)
    enddo  ! jSec
  enddo  ! jCh

  close(un)

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call make_envelope_network_outside(nwk)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine makeRiverSurface__core
!===============================================================
!
!===============================================================
subroutine make_envelope_network_outside(nwk)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_envelope_network_outside'
  type(network_), intent(inout) :: nwk

  type(section_), pointer :: sec, sec2
  type(segment_), pointer :: seg, seg2
  type(surface_), pointer :: sfc, sfc2
  integer, allocatable :: lst_iSec(:)
  integer :: iSec, iSec2, iSec_out
  integer :: iiSec
  integer :: iSeg, iSeg2
  integer :: jSeg, jSeg2
  integer :: i, i2
  integer :: ii, i_start
  real(8) :: lonP, latP
  integer :: stat
  integer :: iter

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  allocate(lst_iSec(nwk%nSec))
  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    sfc => sec%surface

    sec%mSec_bbox_intersect = 0
    do iSec2 = 1, nwk%nSec
      if( iSec2 == iSec ) cycle
      sec2 => nwk%section(iSec2)
      sfc2 => sec2%surface
      if( .not. bboxes_intersect(&
        sfc%south, sfc%north, sfc%west, sfc%east, sfc%lon0, &
        sfc2%south, sfc2%north, sfc2%west, sfc2%east, sfc%lon0 &
      ) ) cycle

      call add(sec%mSec_bbox_intersect)
      lst_iSec(sec%mSec_bbox_intersect) = iSec2
    enddo  ! iSec2

    nullify(sec%iSec_bbox_intersect)
    call cparr(lst_iSec(:sec%mSec_bbox_intersect), sec%iSec_bbox_intersect)
  enddo  ! iSec

  deallocate(lst_iSec)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do iSec_out = 1, nwk%nSec
    sec => nwk%section(iSec_out)
    if( .not. sec%edge(2)%is_outlet ) cycle
    sfc => sec%surface
    call logmsg('Start from section#'//str(iSec_out)//' '//&
      sBBox(sfc%west,sfc%east,sfc%south,sfc%north))

    iSec = iSec_out
    i_start = 1
    iter = 0
    do
      call add(iter)

    loop_find_intersection:&
    do iiSec = 1, sec%mSec_bbox_intersect
      iSec2 = sec%iSec_bbox_intersect(iiSec)
      sec2 => nwk%section(iSec2)
      sfc2 => sec2%surface
      !call logmsg('Section#'//str(iSec2)//' '//&
      !  sBBox(sfc2%west,sfc2%east,sfc2%south,sfc2%north))

      do jSeg = sec%nSeg, 1, -1  ! start from downstream
        iSeg = sec%iSeg(jSeg)
        seg => nwk%segment(iSeg)
        sfc => seg%surface

        do jSeg2 = 1, sec2%nSeg
          iSeg2 = sec2%iSeg(jSeg2)
          seg2 => nwk%segment(iSeg2)
          sfc2 => seg2%surface
          if( .not. bboxes_intersect(&
            sfc%west, sfc%east, sfc%south, sfc%north, sfc%lon0, &
            sfc2%west, sfc2%east, sfc2%south, sfc2%north, sfc2%lon0 &
          ) ) cycle

          i = i_start
          do ii = 1, sfc%n-1
            do i2 = 1, sfc2%n-1
              call calc_intersection_plane(&
                sfc%lon(i), sfc%lat(i), sfc%lon(i+1), sfc%lat(i+1), &
                sfc2%lon(i2), sfc2%lat(i2), sfc2%lon(i2+1), sfc2%lat(i2+1), &
                lonP, latP, stat &
              )
              if( stat /= 0 ) cycle
              call logmsg('P'//slonlat(lonP,latP,12)//' '//&
                'sec#'//str(iSec)//' seg#'//str(iSeg)//&
                ' -> sec#'//str(iSec2)//' seg#'//str(iSeg2))
              i_start = i
              exit loop_find_intersection
            enddo  ! i2
            i = next_cyclic(i, sfc%n-1)
          enddo  ! i
        enddo  ! jSeg2
      enddo  ! jSeg
    enddo& ! iiSec
    loop_find_intersection

    if( iSec2 == iSec ) exit
    iSec = iSec2
    sec => nwk%section(iSec)
    if( iter > 10 ) exit

    enddo

  enddo  ! iSec
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine make_envelope_network_outside
!===============================================================
!
!===============================================================
subroutine make_envelope_network_inside(nwk)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_envelope_network_inside'
  type(network_), intent(inout) :: nwk

  type(section_), pointer :: sec, sec2
  type(edge_), pointer :: edge
  type(connection_), pointer :: conn
  integer :: iSec
  integer :: iConn, jConn
  real(8) :: angle0, angle, angle_max

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    edge => sec%edge(1)
    if( edge%nConn <= 1 ) cycle

    ! 2 to 1
    angle0 = atan2(sec%lat(1)-sec%lat(2), sec%lon(1)-sec%lon(2))

    do
      jConn = 0
      angle_max = -rad_180deg
      do iConn = 1, edge%nConn
        conn => edge%conn(iConn)
        sec2 => nwk%section(conn%iSec)

        ! calc. angle
        if( conn%jEdge == 1 )then
          ! 1 to 2
          angle = atan2(sec2%lat(2)-sec2%lat(1), sec2%lon(2)-sec2%lon(1)) - angle0
        else
          ! n to n-1
          angle = atan2(sec2%lat(sec2%n-1)-sec2%lat(sec2%n), sec2%lon(sec2%n-1)-sec2%lon(sec2%n)) - angle0
        endif
        if( angle < -rad_180deg ) call add(angle, rad_360deg)

        if( angle > angle_max )then
          jConn = iConn
        elseif( angle == angle_max )then

        endif
      enddo  ! iConn

      conn => edge%conn(jConn)
      sec => nwk%section(conn%iSec)
      if( conn%jEdge == 1 )then
        ! n-1 to n
        angle0 = atan2(sec%lat(sec%n)-sec%lat(sec%n-1), sec%lon(sec%n)-sec%lon(sec%n-1))
        edge => sec%edge(2)
      else
        ! 2 to 1
        angle0 = atan2(sec%lat(1)-sec%lat(2), sec%lon(2)-sec%lon(1))
        edge => sec%edge(1)
      endif

      if( sec%i == iSec ) exit
    enddo

  enddo  ! iSec
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine make_envelope_network_inside
!===============================================================
!
!===============================================================
subroutine make_envelope_section(&
  nwk, sec, un &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_envelope_section'
  type(network_), intent(inout) :: nwk
  type(section_), intent(inout), target :: sec
  integer, intent(in) :: un

  type(segment_), pointer :: seg, seg2
  type(surface_), pointer :: sfc, sfc2
  type(surface_), pointer :: ss  ! surface of the section
  real(8), pointer :: sslon(:), sslat(:)
  integer :: jSeg, jSeg2, jSeg_init, jSeg_prev, jSeg_next
  integer :: iSeg, iSeg2
  integer :: i, i2, i3, i_start, i_start_next, i_prev
  integer :: ii
  integer :: is, ie
  integer :: stat
  real(8) :: lonA1, latA1, lonA2, latA2, lonB1, latB1, lonB2, latB2
  real(8) :: lonC, latC, lonC0, latC0
  real(8) :: lonP, latP
  real(8) :: d2, d2_bnd, d2_min
  real(8) :: angle, angle2, theta
  integer :: iter, itermax, iter_check

  real(8) :: DIST_THRESH = 0.1d0  ! [m]

  logical, parameter :: debug = .false.
  logical :: debug_this
  integer, parameter :: jSeg_debug = 0
  integer, parameter :: jSeg2_debug = 0
  real(8), parameter :: lon_debug = 140.247095d0
  real(8), parameter :: lat_debug = 35.423607d0

  debug_this = .false.
  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  ss => sec%surface
  !-------------------------------------------------------------
  ! Initialize 
  !-------------------------------------------------------------
  jSeg = sec%nSeg
  jSeg_init = jSeg
  i_start = 1
  jSeg_prev = 0
  i_prev = 0

  call logmsg('Section#'//str(sec%i)//': start from segment#'//str(jSeg))

  seg => nwk%segment(sec%iSeg(jSeg))
  sfc => seg%surface
  lonP = sfc%lon(1)  ! for log message
  latP = sfc%lat(1)
  if( debug )then
    write(un,"(a)") 'section '//str(sec%i)
  endif

  ss%n = sec%nSeg * 8
  allocate(ss%lon(ss%n))
  allocate(ss%lat(ss%n))
  allocate(sslon(ss%n))
  allocate(sslat(ss%n))

  ss%n = 0
  call append_point(sfc%lon(1), sfc%lat(1), 0)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  itermax = sec%nSeg * 128
  iter_check = sec%nSeg * 8
  iter = 0
  do while( iter < itermax )
    call add(iter)

    iSeg = sec%iSeg(jSeg)
    seg => nwk%segment(iSeg)
    sfc => seg%surface
    i = i_start

    if( debug )then
      call logmsg('seg#'//str(jSeg)//' i#'//str(i)//slonlat(sfc%lon(i),sfc%lat(i),12)//&
        ' P'//slonlat(lonP,latP,12))
      call setlog('+x2')
    endif

    do ii = 1, sfc%n-1
      angle = atan2(sfc%lat(i+1)-sfc%lat(i), sfc%lon(i+1)-sfc%lon(i))

      if( jSeg_prev > 0 .and. ii == 1 )then
        d2_bnd = (lonP - sfc%lon(i))**2 + (latP - sfc%lat(i))**2
        !call logmsg('i '//str(i)//' P'//slonlat(lonP,latP,12)//' d2_bnd: '//str(d2_bnd))
      else
        d2_bnd = 0.d0
      endif

      d2_min = EARTH_R
      !---------------------------------------------------------
      ! Search for intersection with other segments
      !---------------------------------------------------------
      do jSeg2 = 1, sec%nSeg
        if( jSeg2 == jSeg ) cycle

        debug_this = jSeg == jSeg_debug .and. jSeg2 == jSeg2_debug

        iSeg2 = sec%iSeg(jSeg2)
        seg2 => nwk%segment(iSeg2)
        sfc2 => seg2%surface
        !-------------------------------------------------------
        ! Calc. intersection with a segment
        !-------------------------------------------------------
        do i2 = 1, sfc2%n-1
          if( i == i_start .and. jSeg2 == jSeg_prev .and. i2 == i_prev )then
            !call logmsg('i='//str(i)//' jSeg2#'//str(jSeg2)//' i2#'//str(i2)//' == prev; skipped')
            cycle
          endif

          angle2 = atan2(sfc2%lat(i2+1)-sfc2%lat(i2), sfc2%lon(i2+1)-sfc2%lon(i2))
          theta = angle2 - angle
          !-----------------------------------------------------
          ! Sort for consistency of the results of the subroutine
          ! calc_intersection_plane
          !-----------------------------------------------------
          if( sfc%lon(i) < sfc2%lon(i2) )then
            stat = 1
          elseif( sfc%lon(i) > sfc2%lon(i2) )then
            stat = -1
          elseif( sfc%lat(i) < sfc2%lat(i2) )then
            stat = 1
          elseif( sfc%lat(i) > sfc2%lat(i2) )then
            stat = -1
          else
            stat = 1
          endif

          if( stat == 1 )then
            lonA1 = sfc%lon(i)
            latA1 = sfc%lat(i)
            lonA2 = sfc%lon(i+1)
            latA2 = sfc%lat(i+1)
            lonB1 = sfc2%lon(i2)
            latB1 = sfc2%lat(i2)
            lonB2 = sfc2%lon(i2+1)
            latB2 = sfc2%lat(i2+1)
          else
            lonA1 = sfc2%lon(i2)
            latA1 = sfc2%lat(i2)
            lonA2 = sfc2%lon(i2+1)
            latA2 = sfc2%lat(i2+1)
            lonB1 = sfc%lon(i)
            latB1 = sfc%lat(i)
            lonB2 = sfc%lon(i+1)
            latB2 = sfc%lat(i+1)
          endif
          !-----------------------------------------------------
          ! Calc. coords. of the intersection and judge if it is
          ! in the appropriate range
          !-----------------------------------------------------
          call calc_intersection_plane(&
            0.d0, 0.d0, lonA2-lonA1, latA2-latA1, &
            lonB1-lonA1, latB1-latA1, lonB2-lonA1, latB2-latA1, &
            lonC0, latC0, stat &
          )

          if( debug_this .and. &
              abs(sfc%lon(i) - lon_debug) < 5d-7 .and. &
              abs(sfc%lat(i) - lat_debug) < 5d-7 )then
            call logmsg('i#'//str(i2)//&
              ' '//slonlat(sfc2%lon(i2),sfc2%lat(i2))//&
              '-'//slonlat(sfc2%lon(i2+1),sfc2%lat(i2+1))//&
              ' C'//slonlat(lonC0+lonA1,latC0+latA1)//' '//str(stat))
            if( stat == 0 )then
              lonC = lonC0 + lonA1
              latC = latC0 + latA1
              d2 = (lonC-sfc%lon(i))**2 + (latC-sfc%lat(i))**2
              call logmsg('  d2: '//str(d2))
            endif
          endif

          if( stat /= 0 ) cycle

          lonC = lonC0 + lonA1
          latC = latC0 + latA1

          d2 = (lonC-sfc%lon(i))**2 + (latC-sfc%lat(i))**2
          if( d2 <= d2_bnd ) cycle  ! closer to the origin than the previous intersection
          if( d2 > d2_min ) cycle  ! farther from the origin than the intersection already found

          !call logmsg(&
          !  'ii '//str(ii)//' d2_bnd '//str(d2_bnd)//' d2_min '//str(d2_min)//&
          !'\n  seg#'//str(jSeg)//' i#'//str(i)//' '//&
          !  slonlat(sfc%lon(i),sfc%lat(i))//' - '//slonlat(sfc%lon(i+1),sfc%lat(i+1))//&
          !'\n  seg#'//str(jSeg2)//' i#'//str(i2)//' '//&
          !  slonlat(sfc2%lon(i2),sfc2%lat(i2))//' - '//slonlat(sfc2%lon(i2+1),sfc2%lat(i2+1))//&
          !'\n  C'//slonlat(lonC,latC,12)//' d2: '//str(d2)//' (bnd+'//str(d2-d2_bnd)//')')
          !-----------------------------------------------------
          ! Update intersection info.
          !-----------------------------------------------------
          i_start_next = i2
          jSeg_next = jSeg2
          lonP = lonC
          latP = latC
          d2_min = d2
        enddo  ! i2
      enddo  ! jSeg2

      ! Exit if an intersection was found at the appropriate position
      if( d2_min /= EARTH_R )then
        stat = 0
        exit
      endif

      ! Move to the next point
      i = next_cyclic(i, sfc%n-1)

      if( debug )then
        write(un,"(a)") str((/sfc%lon(i),sfc%lat(i)/),'f20.15')
      endif

      ! Exit if reached the initial point
      if( jSeg == jSeg_init .and. i == 1 )then
        stat = -1
        exit
      endif

      ! Append the point to the list
      call append_point(sfc%lon(i), sfc%lat(i), ss%n*2)
    enddo ! ii

    if( stat > 0 )then
      call errend(ERROR_CODE__CONDITION, 'Intersection was not found.'//&
      '\niSec: '//str(sec%i))
    endif

    if( debug )then
      write(un,"(a)") str((/lonP,latP/),'f20.15')
      call setlog('-x2')
    endif
    !-----------------------------------------------------------
    ! Exit if reached the beggining point
    !-----------------------------------------------------------
    if( stat == -1 ) exit
    !-----------------------------------------------------------
    ! Append the point to the list
    !-----------------------------------------------------------
    call append_point(lonP, latP, ss%n*2)
    !-----------------------------------------------------------
    ! Check if envelope is cycling
    ! - Failure if it is cycling
    !-----------------------------------------------------------
    if( iter == iter_check )then
      if( size(sslon) < ss%n )then
        call realloc(sslon, ss%n*2, clear=.true.)
        call realloc(sslat, ss%n*2, clear=.true.)
      endif
      sslon(:ss%n-1) = ss%lon(:ss%n-1)
      sslat(:ss%n-1) = ss%lat(:ss%n-1)
      call sort2(sslon(:ss%n-1), sslat(:ss%n-1))
      call search2(lonP, latP, sslon(:ss%n-1), sslat(:ss%n-1), is, ie, stat)
      if( stat == 0 )then
        call errend(ERROR_CODE__CONDITION, &
          'Failed to construct envelope, cycling unexpectedly.'//&
        ' iSec: '//str(sec%i))
      endif
      call mul(iter_check, 2)
    endif
    !-----------------------------------------------------------
    !
    !-----------------------------------------------------------
    i_prev = i
    i_start = i_start_next
    jSeg_prev = jSeg
    jSeg = jSeg_next
  enddo  ! while iter < itermax

  if( iter == itermax )then
    call errend(ERROR_CODE__CONDITION, 'Iteration limit.'//&
    '\niSec: '//str(sec%i))
  endif

  deallocate(sslon, sslat)
  !-------------------------------------------------------------
  ! Simplify
  !-------------------------------------------------------------
!print*, ss%n, size(ss%lon)
!call logmsg(str(ss%lon(ss%n-2:ss%n)))
!call logmsg(str(ss%lat(ss%n-2:ss%n)))

  i = 1
  do while( i < ss%n )
    i2 = next_cyclic(i, ss%n)
    i3 = next_cyclic(i2, ss%n)
    if( dist_earth(ss%lon(i), ss%lat(i), ss%lon(i3), ss%lat(i3)) < DIST_THRESH )then
      if( dist_earth(ss%lon(i), ss%lat(i), ss%lon(i2), ss%lat(i2)) < DIST_THRESH .and. &
          dist_earth(ss%lon(i2), ss%lat(i2), ss%lon(i3), ss%lat(i3)) < DIST_THRESH )then
        !call logmsg('remove i#'//str(i2))
        if( i2 < ss%n )then
          ss%lon(i2:ss%n-1) = ss%lon(i3:ss%n)
          ss%lat(i2:ss%n-1) = ss%lat(i3:ss%n)
        endif
        call add(ss%n, -1)
        cycle
      endif
    endif
    i = i2
  enddo  ! i

!print*, ss%n, size(ss%lon)
!call logmsg(str(ss%lon(ss%n-2:ss%n)))
!call logmsg(str(ss%lat(ss%n-2:ss%n)))
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  lonP = ss%lon(1)  ! copy needed since ss%lon may be reallocated
  latP = ss%lat(1) 
  call append_point(lonP, latP, ss%n+1)
  call realloc(ss%lon, ss%n, clear=.false.)
  call realloc(ss%lat, ss%n, clear=.false.)
!print*, ss%n, size(ss%lon)
!call logmsg(str(ss%lon(ss%n-2:ss%n)))
!call logmsg(str(ss%lat(ss%n-2:ss%n)))
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
!
!---------------------------------------------------------------
subroutine append_point(lon, lat, n_new)
  implicit none
  real(8), intent(in) :: lon, lat
  integer, intent(in) :: n_new

  if( ss%n == size(ss%lon) )then
    call realloc(ss%lon, n_new, clear=.false.)
    call realloc(ss%lat, n_new, clear=.false.)
  endif
  call add(ss%n)
  ss%lon(ss%n) = lon
  ss%lat(ss%n) = lat
end subroutine append_point
!---------------------------------------------------------------
end subroutine make_envelope_section
!===============================================================
!
!===============================================================
subroutine make_segment_envelope(&
  lonA1, latA1, lonA2, latA2, &
  width, ndiv_circle, ndiv_line, &
  sfc &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_segment_envelope'
  real(8), intent(in) :: lonA1, latA1, lonA2, latA2
  real(8), intent(in) :: width  ! [m]
  integer, intent(in) :: ndiv_circle, ndiv_line
  type(surface_), intent(inout) :: sfc

  real(8) :: rlonA1, rlatA1, rlonA2, rlatA2
  real(8) :: xA1, yA1, zA1, xA2, yA2, zA2
  real(8) :: theta
  real(8) :: xH, yH, zH
  real(8) :: xL, yL, zL
  real(8) :: xC1, yC1, zC1, xC2, yC2, zC2, xC, yC, zC
  real(8) :: rlonC, rlatC
  real(8) :: xD1, yD1, zD1, xD2, yD2, zD2
  real(8) :: lonD1, latD1, lonD2, latD2
  real(8) :: psi
  real(8) :: dist1, dist2
  integer :: i, j

  real(8), pointer :: sfc_up(:,:), sfc_down(:,:), &
                      sfc_left(:,:), sfc_right(:,:)

  integer :: un
  logical :: debug_this = .false.

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( debug_this )then
    open(newunit=un, file='tmp/surface.txt', status='replace')
  endif

  allocate(sfc_up(1:ndiv_circle/2-1,2))
  allocate(sfc_down(1:ndiv_circle/2-1,2))
  allocate(sfc_left(0:ndiv_line,2))
  allocate(sfc_right(0:ndiv_line,2))

  if( debug_this )then
    call logmsg('west: '//slonlat(lonA1,latA1))
    call logmsg('east: '//slonlat(lonA2,latA2))
  endif

  rlonA1 = lonA1 * d2r
  rlatA1 = latA1 * d2r
  rlonA2 = lonA2 * d2r
  rlatA2 = latA2 * d2r

  call traperr( spherical_to_cartesian_rad(rlonA1, rlatA1, xA1, yA1, zA1) )
  call traperr( spherical_to_cartesian_rad(rlonA2, rlatA2, xA2, yA2, zA2) )

  theta = dist_earth(lonA1, latA1, lonA2, latA2) / EARTH_R
  if( debug_this )then
    call logmsg('angle b/w west edge and east edge: '//str(theta*r2d))
  endif
  !-----------------------------------------------------------
  ! Angle
  !-----------------------------------------------------------
  psi = width / EARTH_R  ![rad]
  if( debug_this )then
    call logmsg('psi: '//str(psi*r2d)//' [deg]')
  endif
  !-----------------------------------------------------------
  ! H := normal of plane O-Pw-Pe
  !-----------------------------------------------------------
  call calc_cross_product(xA1, yA1, zA1, xA2, yA2, zA2, xh, yh, zh)
  call normalize_vector(xh, yh, zh)
  !-------------------------------------------------------------
  ! Circle 1 (upstream)
  !
  ! L := normal of plane O-Pw-S, L = H x Pw
  ! S = Pw + uH (u>0)
  !-------------------------------------------------------------
  call calc_cross_product(xH, yH, zH, xA1, yA1, zA1, xL, yL, zL)
  call normalize_vector(xL, yL, zL)

  call calc_coords_ortho_2(&
    xA1, yA1, zA1, xL, yL, zL, psi, &
    xC1, yC1, zC1, xC2, yC2, zC2 &
  )

  if( debug_this )then
    write(un,"(a)") 'circle_west '//str(ndiv_circle/2-1)
    write(un,"(a)") 'center '//str((/lonA1,latA1/),'f20.15',' ')
  endif

  do i = 1, ndiv_circle/2-1
    call rotate__3d(&
      xC1, yC1, zC1, xA1, yA1, zA1, rad_360deg*i/ndiv_circle, &
      xD1, yD1, zD1 &
    )
    call traperr( cartesian_to_spherical_deg(xD1, yD1, zD1, lonD1, latD1) )
    sfc_up(i,1) = lonD1
    sfc_up(i,2) = latD1

    if( debug_this )then
      write(un,"(a)") 'up   '//str((/lonD1,latD1/),'f20.15',' ')
    endif
  enddo
  !-------------------------------------------------------------
  ! Circle 2 (down)
  !
  ! L := normal of plane O-Pe-S, L = H x Pe
  ! S = Pe - uH (u>0)
  !-------------------------------------------------------------
  call calc_cross_product(xH, yH, zH, xA2, yA2, zA2, xL, yL, zL)
  call normalize_vector(xL, yL, zL)

  call calc_coords_ortho_2(&
    xA2, yA2, zA2, xL, yL, zL, psi, &
    xC1, yC1, zC1, xC2, yC2, zC2 &
  )

  if( debug_this )then
    write(un,"(a)") 'circle_east '//str(ndiv_circle/2-1)
    write(un,"(a)") 'center '//str((/lonA2,latA2/),'f20.15',' ')
  endif

  do i = 1, ndiv_circle/2-1
    call rotate__3d(&
      xC2, yC2, zC2, xA2, yA2, zA2, rad_360deg*i/ndiv_circle, &
      xD2, yD2, zD2 &
    )
    call traperr( cartesian_to_spherical_deg(xD2, yD2, zD2, lonD2, latD2) )
    sfc_down(i,1) = lonD2
    sfc_down(i,2) = latD2

    if( debug_this )then
      write(un,"(a)") 'down '//str((/lonD2,latD2/),'f20.15',' ')
    endif
  enddo
  !-------------------------------------------------------------
  ! Line
  !-------------------------------------------------------------
  if( debug_this )then
    call logmsg('lines')
    write(un,"(a)") 'lines '//str(ndiv_line+1)
  endif

  do i = 0, ndiv_line
    if( debug_this )then
      call logmsg('i = '//str(i))
    endif

    call rotate__3d(&
      xA1, yA1, zA1, xH, yH, zH, theta*i/ndiv_line, &
      xC1, yC1, zC1 &
    )
    call rotate__3d(&
      xA2, yA2, zA2, xH, yH, zH, -theta*(ndiv_line-i)/ndiv_line, &
      xC2, yC2, zC2 &
    )
    xC = (xC1 + xC2) / 2
    yC = (yC1 + yC2) / 2
    zC = (zC1 + zC2) / 2
    call normalize_vector(xC, yC, zC)

    call calc_cross_product(xH, yH, zH, xC, yC, zC, xL, yL, zL)
    call normalize_vector(xL, yL, zL)

    if( debug_this )then
      call logmsg('C('//str((/xC,yC,zC/),'es20.13',', ')//')')
      call logmsg('L('//str((/xL,yL,zL/),'es20.13',', ')//')')
    endif

    call calc_coords_ortho_2(&
      xC, yC, zC, xL, yL, zL, psi, &
      xD1, yD1, zD1, xD2, yD2, zD2 &
    )

    call traperr( cartesian_to_spherical_deg(xD1, yD1, zD1, lonD1, latD1) )
    call traperr( cartesian_to_spherical_deg(xD2, yD2, zD2, lonD2, latD2) )

    if( debug_this )then
      call traperr( cartesian_to_spherical_rad(xC, yC, zC, rlonC, rlatC) )
      dist1 = dist_earth(rlonC*r2d, rlatC*r2d, lonD1, latD1)
      dist2 = dist_earth(rlonC*r2d, rlatC*r2d, lonD2, latD2)
      call logmsg('D1'//slonlat(lonD1,latD1)//' dist '//str(dist1))
      call logmsg('D2'//slonlat(lonD2,latD2)//' dist '//str(dist2))
      write(un,"(a)") 'center '//str((/rlonC*r2d,rlatC*r2d/),'f20.15',' ')
      write(un,"(a)") 'north '//str((/lonD1,latD1/),'f20.15',' ')
      write(un,"(a)") 'south '//str((/lonD2,latD2/),'f20.15',' ')
    endif

    sfc_left(i,1) = lonD1
    sfc_left(i,2) = latD1
    sfc_right(i,1) = lonD2
    sfc_right(i,2) = latD2
  enddo  ! i

  if( debug_this )then
    close(un)
  endif
  !-------------------------------------------------------------
  ! Copy coords.
  !-------------------------------------------------------------
  sfc%n = ndiv_circle + ndiv_line*2 + 1
  allocate(sfc%lon(sfc%n), sfc%lat(sfc%n))

  i = 0

  do j = ndiv_circle/4, ndiv_circle/2-1
    call add(i)
    sfc%lon(i) = sfc_down(j,1)
    sfc%lat(i) = sfc_down(j,2)
  enddo

  do j = 0, ndiv_line
    call add(i)
    sfc%lon(i) = sfc_left(ndiv_line-j,1)
    sfc%lat(i) = sfc_left(ndiv_line-j,2)
  enddo

  do j = 1, ndiv_circle/2-1
    call add(i)
    sfc%lon(i) = sfc_up(j,1)
    sfc%lat(i) = sfc_up(j,2)
  enddo

  do j = 0, ndiv_line
    call add(i)
    sfc%lon(i) = sfc_right(j,1)
    sfc%lat(i) = sfc_right(j,2)
  enddo

  do j = 1, ndiv_circle/4
    call add(i)
    sfc%lon(i) = sfc_down(j,1)
    sfc%lat(i) = sfc_down(j,2)
  enddo

  sfc%lon0 = .false.
  sfc%west = minval(sfc%lon)
  sfc%east = maxval(sfc%lon)
  sfc%south = minval(sfc%lat)
  sfc%north = maxval(sfc%lat)
  !---------------------------------------------------------------
  !
  !---------------------------------------------------------------
  deallocate(sfc_up, sfc_down, sfc_left, sfc_right)
  !---------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine make_segment_envelope
!===============================================================
!
!===============================================================
subroutine calc_segment_width(nwk, method)
  use c1_obs_params, only: &
    read_rivwth_params
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calc_segment_width'
  type(network_), intent(inout) :: nwk
  character(*), intent(in) :: method

  type(channel_), pointer :: ch
  type(section_), pointer :: sec
  type(segment_), pointer :: seg
  real(8) :: width_s, width_c, depth_s, depth_c, hight_s, hight_c
  real(8) :: width_max
  integer :: jCh
  integer :: jSec
  integer :: jSeg

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( method )
  !-------------------------------------------------------------
  ! Case: Pseudo-regime law (疑似レジーム則)
  case( CRSSCT_METHOD__TAKESHIMA2025 )
    call read_rivwth_params(&
      method, &
      width_s, width_c, depth_s, depth_c, hight_s, hight_c &
    )

    width_max = 0.d0
    do jCh = 1, nwk%nCh
      ch => nwk%channel(jCh)
      do jSec = 1, ch%nSec
        sec => nwk%section(ch%iSec(jSec))
        do jSeg = 1, sec%nSeg
          seg => nwk%segment(sec%iSeg(jSeg))
          seg%width = max(width_c * seg%upa ** width_s, SEGMENT_WIDTH_LLIM)

          width_max = max(width_max, seg%width)
        enddo  ! jSeg
      enddo  ! jSec
    enddo  ! jCh

    call logmsg('width max: '//str(width_max))
  !-------------------------------------------------------------
  ! Case: ERROR
  case default

  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine calc_segment_width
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
subroutine calc_coords_ortho_2(&
  x0, y0, z0, xl, yl, zl, psi, &
  x1, y1, z1, x2, y2, z2 &
)
  implicit none
  real(8), intent(in) :: x0, y0, z0  ! base point A
  real(8), intent(in) :: xl, yl, zl  ! normal of plane OAC
  real(8), intent(in) :: psi  ! [rad]
  real(8), intent(out) :: x1, y1, z1, x2, y2, z2  ! points C1, C2

  real(8) :: u, v

  u = y0*zl - z0*yl  ! a_H
  v = z0*xl - x0*zl  ! b_H

  x1 = x0*cos(psi) + u*sin(psi)
  y1 = y0*cos(psi) + v*sin(psi)
  z1 = (1.d0 - x1**2 - y1**2)**0.5d0

  x2 = x0*cos(psi) - u*sin(psi)
  y2 = y0*cos(psi) - v*sin(psi)
  z2 = (1.d0 - x2**2 - y2**2)**0.5d0
end subroutine
!===============================================================
!
!===============================================================
subroutine get_rotate_matrix__3d(n1, n2, n3, theta, r)
  implicit none
  real(8), intent(in) :: n1, n2, n3  ! unit vector of the axis
  real(8), intent(in) :: theta  ! rotation angle [rad]
  real(8), intent(out) :: r(:,:)  !(3,3)

  real(8) :: s, t

  s = cos(theta)
  t = sin(theta)

  r(1,1) = n1*n1*(1-s) + s
  r(1,2) = n1*n2*(1-s) - n3*t
  r(1,3) = n1*n3*(1-s) + n2*t
  r(2,1) = n2*n1*(1-s) + n3*t
  r(2,2) = n2*n2*(1-s) + s
  r(2,3) = n2*n3*(1-s) - n1*t
  r(3,1) = n3*n1*(1-s) - n2*t
  r(3,2) = n3*n2*(1-s) + n1*t
  r(3,3) = n3*n3*(1-s) + s
end subroutine get_rotate_matrix__3d
!===============================================================
!
!===============================================================
subroutine rotate__3d(&
  xa, ya, za, n1, n2, n3, theta, &
  xb, yb, zb &
)
  implicit none
  real(8), intent(in) :: xa, ya, za  ! point to rotate
  real(8), intent(in) :: n1, n2, n3  ! unit vector of rotation axis
  real(8), intent(in) :: theta  ! rotation angle  ![rad]
  real(8), intent(out) :: xb, yb, zb  ! rotated point

  real(8) :: r(3,3)

  call get_rotate_matrix__3d(n1, n2, n3, theta, r)

  xb = r(1,1)*xa + r(1,2)*ya + r(1,3)*za
  yb = r(2,1)*xa + r(2,2)*ya + r(2,3)*za
  zb = r(3,1)*xa + r(3,2)*ya + r(3,3)*za
end subroutine rotate__3d
!===============================================================
!
!===============================================================
subroutine calc_coords_in_direction(&
  clat, dlon, dlat, dist, lon, lat &
)
  implicit none
  real(8), intent(in) :: clat  ![rad]
  real(8), intent(in) :: dlon, dlat  ![rad]
  real(8), intent(in) :: dist  ![m in unit ellips]
  real(8), intent(out) :: lon, lat  ![rad]

  real(8), parameter :: a = 1.d0  ! semi-major axis
  real(8), parameter :: e2 = EARTH_E2
  real(8) :: s, w

  w = 1.d0 - e2 * sin(clat)**2

  if( dlon == 0.d0 )then
    lat = sign(dist/a * w**3 / (1.d0 - e2), dlat)
    lon = 0.d0
  elseif( dlat == 0.d0 )then
    lat = 0.d0
    lon = sign(dist/a * w / cos(clat), dlon)
  else
    s = dlon / dlat
    lat = sign(dist/a * ( w / (((1.d0 - e2) / w)**2 + (s*cos(clat))**2) )**0.5d0, dlat)
    lon = lat * s
  endif
end subroutine calc_coords_in_direction
!===============================================================
!
!===============================================================
subroutine normalize_vector(x, y, z)
  implicit none
  real(8), intent(inout) :: x, y, z

  real(8) :: d

  d = (x**2 + y**2 + z**2)**0.5d0
  x = x / d
  y = y / d
  z = z / d
end subroutine normalize_vector
!===============================================================
! Calc. relative coords. of the point C1 such that:
! - ($clon,$clat) are means of coords. of C1, C2
! - Distantce b/w C1 and C2 is $dist on the unit ellipsoid
! - The vector (0,0) - C1 is +90 degree from the vector (0,0) - 
!   (dlon,dlat)
!===============================================================
subroutine calc_coords_ortho(&
  clat, dlon, dlat, dist, lon, lat &
)
  implicit none
  real(8), intent(in) :: clat  ! [rad]
  real(8), intent(in) :: dlon, dlat  ! [rad or deg]
  real(8), intent(in) :: dist  ! [m on the unit ellips]
  real(8), intent(out) :: lon, lat  ! [rad]
  
  call calc_coords_in_direction(&
    clat, -dlat, dlon, dist, lon, lat &
  )
end subroutine calc_coords_ortho
!===============================================================
! Calc. coords. of intersection of A1A2 and B1B2
! stat = -1: parallel
!        0: intersect (intersection on the edge is included)
!        1: not intersect
!===============================================================
subroutine calc_intersection_plane(&
  xA1, yA1, xA2, yA2, &
  xB1, yB1, xB2, yB2, &
  x, y, stat &
)
  implicit none
  real(8), intent(in) :: xA1, yA1, xA2, yA2
  real(8), intent(in) :: xB1, yB1, xB2, yB2
  real(8), intent(out) :: x, y
  integer, intent(out) :: stat

  real(8) :: aA, bA, cA, aB, bB, cB

  aA =  yA2 - yA1
  bA = -xA2 + xA1
  cA = -xA1*yA2 + xA2*yA1

  aB =  yB2 - yB1
  bB = -xB2 + xB1
  cB = -xB1*yB2 + xB2*yB1

  if( abs(aA*bB) == abs(aB*bA) )then
    ! parallel
    stat = 9
    x = 0.d0
    y = 0.d0
  else
    x = -(cA*bB-cB*bA) / (aA*bB-aB*bA)
    y = -(cA*aB-cB*aA) / (bA*aB-bB*aA)
    if( get_stat(x, y, xA1, yA1, xA2, yA2) == 0 .and. &
        get_stat(x, y, xB1, yB1, xB2, yB2) == 0 )then
      stat = 0
    else
      stat = 1
    endif
  endif

contains
integer function get_stat(x, y, x1, y1, x2, y2) result(res)
  implicit none
  real(8), intent(in) :: x, y
  real(8), intent(in) :: x1, y1, x2, y2

  if( x > max(x1,x2) .or. x < min(x1,x2) .or. &
      y > max(y1,y2) .or. y < min(y1,y2) )then
    res = 1
  else
    res = 0
  endif
end function get_stat
end subroutine calc_intersection_plane
!===============================================================
!
!===============================================================
end module mod_surface

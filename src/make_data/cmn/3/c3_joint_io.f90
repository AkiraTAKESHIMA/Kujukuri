module c3_joint_io
  use lib_const
  use lib_base
  use lib_log
  use lib_io
  use c1_const
  use c3_joint_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  ! General

  ! J-FlwDir and RRI

  ! J-FlwDir and NLNI
  public :: get_topdir_rt_nlni2jflw_wsCode
  public :: get_dir_rt_nlni2jflw_wsCode
  public :: get_dir_rt_nlni2jflw_wsCode_merged

  public :: get_dir_rt_nlni2jflw

  ! Model data
  public :: get_f_model_network
  public :: get_f_model_network_upperarea
  public :: get_f_model_envelope_segment
  public :: get_f_model_envelope_section
  public :: get_f_model_crosssection
  public :: get_f_model_network_report
  !-------------------------------------------------------------
  ! Interfaces
  !-------------------------------------------------------------
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c3_joint_io'
  !-------------------------------------------------------------
contains
!===============================================================
! NLNI 流域メッシュデータ
! 3次メッシュ1/10細分区画(100mメッシュ)
! https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-W07.html
!===============================================================
character(CLEN_PATH) function get_topdir_rt_nlni2jflw_wsCode() result(res)
  use c3_jflw_const
  implicit none

  res = joinpath(JFLW_DIR_TILED, 'rt_nlni-wsCode_to_jflw-bsnId')
end function get_topdir_rt_nlni2jflw_wsCode
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_dir_rt_nlni2jflw_wsCode(&
    tx, ty, tx_nlni, ty_nlni) result(res)
  use c3_jflw_io, only: &
        jflw_tilename
  use c3_nlni_io, only: &
        nlni_tilename
  implicit none
  integer, intent(in) :: tx, ty
  integer, intent(in) :: tx_nlni, ty_nlni

  res = joinpath(get_topdir_rt_nlni2jflw_wsCode(), &
      nlni_tilename(tx_nlni,ty_nlni)//'_to_'//jflw_tilename(tx,ty))
end function get_dir_rt_nlni2jflw_wsCode
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_dir_rt_nlni2jflw_wsCode_merged() result(res)
  implicit none

  res = joinpath(get_topdir_rt_nlni2jflw_wsCode(), 'merged')
end function get_dir_rt_nlni2jflw_wsCode_merged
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
character(CLEN_PATH) function get_dir_rt_nlni2jflw(&
  resl_nlni, resl_jflw, &
  tx_nlni, ty_nlni, tx_jflw, ty_jflw &
) result(res)
  use c3_jflw_const
  use c3_jflw_io, only: &
        jflw_tilename
  use c3_nlni_io, only: &
        nlni_tilename
  implicit none
  character(*), intent(in) :: resl_nlni
  character(*), intent(in) :: resl_jflw
  integer, intent(in) :: tx_nlni, ty_nlni
  integer, intent(in) :: tx_jflw, ty_jflw

  res = joinpath(JFLW_DIR_TILED, resl_jflw, 'rt_from_nlni-'//str(resl_nlni), &
          nlni_tilename(tx_nlni,ty_nlni)//'_to_'//jflw_tilename(tx_jflw,ty_jflw))
end function get_dir_rt_nlni2jflw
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
character(CLEN_PATH) function get_f_model_network(&
  modelNetworkName, id, ext &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_network'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: id
  character(*), intent(in) :: ext

  f = joinpath(DIR_MODEL, 'network_StrRank', &
    modelNetworkname, 'network', &
    ext, str(id)//'.'//str(ext) &
  )
end function get_f_model_network
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_network_upperarea(&
  modelNetworkName, meshType, resl, &
  id &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_network_upperarea'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  f = joinpath(DIR_MODEL, 'network_StrRank', &
    modelNetworkName, 'upa_segment', &
    str(meshType), resl, str(id)//'.bin' &
  )
end function get_f_model_network_upperarea
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_envelope_segment(&
  modelNetworkName, crossSectionMethod, &
  id &
) result(f)
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_envelope_segment'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionMethod
  character(*), intent(in) :: id

  f = joinpath(DIR_MODEL, 'network_StrRank', &
    modelNetworkName, 'envelope_segment', crossSectionMethod, &
    str(id)//'.json' &
  )
end function get_f_model_envelope_segment
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_envelope_section(&
  modelNetworkName, crossSectionMethod, &
  id &
) result(f)
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_envelope_section'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionMethod
  character(*), intent(in) :: id

  f = joinpath(DIR_MODEL, 'network_StrRank', &
    modelNetworkName, 'envelope_section', crossSectionMethod, &
    str(id)//'.json' &
  )
end function get_f_model_envelope_section
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_crosssection(&
  modelNetworkName, crossSectionMethod, &
  var, id, ext &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_f_model_crosssection'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionMethod
  character(*), intent(in) :: var
  character(*), intent(in) :: id
  character(*), intent(in) :: ext

  f = joinpath(DIR_MODEL, 'network_StrRank', &
    modelNetworkName, 'crossSection', crossSectionMethod, &
    var, ext, str(id)//'.'//str(ext) &
  )
end function get_f_model_crosssection
!===============================================================
!
!===============================================================
character(CLEN_PATH) function get_f_model_network_report(&
  modelNetworkName, id &
) result(f)
  implicit none
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: id

  f = joinPath(DIR_MODEL, 'network_StrRank', &
    modelNetworkName, 'network', 'report', str(id)//'.txt')
end function get_f_model_network_report
!===============================================================
!
!===============================================================
end module c3_joint_io

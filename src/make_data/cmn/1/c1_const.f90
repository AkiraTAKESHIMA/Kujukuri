module c1_const
  use lib_const
  implicit none

  ! Directory
  character(CLEN_PATH), parameter :: DIR_TOP = '/data10/atakeshima/Kujukuri'
  character(CLEN_PATH), parameter :: DIR_DATA = trim(DIR_TOP)//'/data'

  ! SPRING
  character(CLEN_PATH), parameter :: DIR_SPRING_MAIN = trim(DIR_TOP)//'/src/SPRING/main/std'
  character(CLEN_PATH), parameter :: &
     PROG_SPRING_MAKE_GRID_DATA = trim(DIR_SPRING_MAIN)//'/make_grid_data/main.exe'
  character(CLEN_PATH), parameter :: &
     PROG_SPRING_REMAP          = trim(DIR_SPRING_MAIN)//'/remap/main.exe'
  character(CLEN_PATH), parameter :: &
     PROG_SPRING_MERGE          = trim(DIR_SPRING_MAIN)//'/merge_remapping_tables/main.exe'
  character(CLEN_PATH), parameter :: &
     PROG_SPRING_RASTERIZE      = trim(DIR_SPRING_MAIN)//'/rasterize/main.exe'

  ! Resolution
  character(CLEN_KEY), parameter :: RESOLUTION__100M = '100m'
  character(CLEN_KEY), parameter :: RESOLUTION__3SEC = '3sec'
  character(CLEN_KEY), parameter :: RESOLUTION__1SEC = '1sec'

  ! Variable
  character(CLEN_KEY), parameter :: VARNAME__FDR = 'dir'
  character(CLEN_KEY), parameter :: VARNAME__UPG = 'upg'
  character(CLEN_KEY), parameter :: VARNAME__ELV = 'elv'
  character(CLEN_KEY), parameter :: VARNAME__UPA = 'upa'
  character(CLEN_KEY), parameter :: VARNAME__WTH = 'wth'
  character(CLEN_KEY), parameter :: VARNAME__LANDUSE = 'landuse'

  integer, parameter :: MODE_TOPOMODIFICATION__AUTO = -1
  !character(CLEN_KEY), parameter :: ELVOPT__RMRIV  = 'rmriv'
  !character(CLEN_KEY), parameter :: ELVOPT__FILDEP = 'fildep'
  !character(CLEN_KEY), parameter :: DIROPT__FITDIR = 'fitdir'

  character(CLEN_KEY), parameter :: CRSSCT_METHOD__TAKESHIMA2025 = 'Takeshima2025'

  ! Catchment number
  integer, parameter :: CAT_MISS = -9999

  ! Coordinates
  real(8), parameter :: LONLAT_MISS = -999.d0

  ! Distance
  real(8), parameter :: DIST_MISS = -9999.d0

  real(8), parameter :: BASIN_AREA_THRESH_M2 = 100.d0  ![m2]

  ! Eearth's shape
  character(CLEN_VAR), parameter :: EARTH_GEOSYS = EARTH_GEOSYS__WGS84
  character(CLEN_VAR), parameter :: EARTH_RTYP = EARTH_RTYP__AUTHALIC
  real(8), parameter :: EARTH_R  = EARTH_CONST__WGS84_R_AUTHALIC
  real(8), parameter :: EARTH_E2 = 0.d0
  real(8), parameter :: EARTH_E  = sqrt(EARTH_E2)
end module c1_const

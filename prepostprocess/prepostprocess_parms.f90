module prepostprocess_parms
  use math
  use ocean_parms
  implicit none
  
  real(kind=dbl), parameter :: tNuss      = 0._dbl
  integer,        parameter :: avrg_start = 1750
  integer,        parameter :: avrg_end   = 1800
  integer,        parameter :: snpsht1    = 0
  integer,        parameter :: snpsht2    = 1
  integer,        parameter :: snpsht3    = 2
  
  character(len=*), parameter :: path_nuss       = 'data/Nuss.dat'
  character(len=*), parameter :: path_ocean_temp = 'data_no_diff/data_ocean_temp/Temp-'
  character(len=*), parameter :: path_ocean_velc = 'data_no_diff/data_ocean_veloc/Velc-'
  character(len=*), parameter :: path_ocean_flux = 'data_no_diff/data_ocean_fluxu/Fluxu-'
  
  integer,        parameter :: nd_prepostprocess   = nd_ocean+1
  integer,        parameter :: jmax_prepostprocess = 297 !jmax_ocean
  real(kind=dbl), parameter :: r_ud_prepostprocess = r_ud_ocean
  
end module prepostprocess_parms
module outputmod
  use math
  use io
  use ocean_parms
  implicit none; public
  
  real(kind=dbl), parameter :: tNuss      = 0._dbl
  integer,        parameter :: avrg_start = 1300
  integer,        parameter :: avrg_end   = 1750
  integer,        parameter :: snpsht1    = 0
  integer,        parameter :: snpsht2    = 1
  integer,        parameter :: snpsht3    = 2
  
  character(len=*), parameter :: path_nuss       = 'data/Nuss.dat'
  character(len=*), parameter :: path_ocean_temp = 'data/data_ocean_temp/Temp-'
  character(len=*), parameter :: path_ocean_velc = 'data/data_ocean_veloc/Velc-'
  character(len=*), parameter :: path_ocean_flux = 'data/data_ocean_fluxu/Fluxu-'
  
  integer,        parameter :: nd    = nd_ocean+1
  integer,        parameter :: jms   =       jmax_ocean * ( jmax_ocean+1 ) / 2 + jmax_ocean   + 1
  integer,        parameter :: jmv   = 3 * ( jmax_ocean * ( jmax_ocean+1 ) / 2 + jmax_ocean ) + 1
  real(kind=dbl), parameter :: dtime = one / ( avrg_end - avrg_start )
  
  interface
    module subroutine nuss_curve_sub()
    end subroutine nuss_curve_sub
    
    module subroutine save_avrg_flux_sub()
    end subroutine save_avrg_flux_sub
    
    module subroutine save_snpsht_flux_sub()
    end subroutine save_snpsht_flux_sub
    
    module subroutine save_avrg_temp_sub()
    end subroutine save_avrg_temp_sub
    
    module subroutine save_snpsht_temp_sub()
    end subroutine save_snpsht_temp_sub
    
    module subroutine save_avrg_velc_sub()
    end subroutine save_avrg_velc_sub
    
    module subroutine save_snpsht_velc_sub()
    end subroutine save_snpsht_velc_sub
  end interface
  
end module outputmod
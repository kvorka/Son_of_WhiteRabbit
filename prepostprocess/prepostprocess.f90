module prepostprocess
  use io
  use sph
  use radial_grid
  use prepostprocess_parms
  implicit none
  
  type, public :: T_prepostprocess
    integer        :: nd, jmax, jms, jmv, ndataScal, ndataVect
    real(kind=dbl) :: r_ud, dtime
    
    type(T_radialGrid) :: rad_grid
    
    contains
    
    procedure, pass :: init_sub => init_prepostprocess_sub
    procedure, pass :: diag_sub => diag_prepostprocess_sub
    
    procedure, pass :: save_avrg_flux_sub
    procedure, pass :: save_snpsht_flux_sub
    procedure, pass :: save_avrg_temp_sub
    procedure, pass :: save_snpsht_temp_sub
    procedure, pass :: save_avrg_velc_sub
    procedure, pass :: save_snpsht_velc_sub
    procedure, pass :: save_spectra_velc_sub
    
  end type T_prepostprocess
  
  interface
    module subroutine init_prepostprocess_sub(this)
      class(T_prepostprocess), intent(inout) :: this
    end subroutine init_prepostprocess_sub
    
    module subroutine diag_prepostprocess_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine diag_prepostprocess_sub
    
    module subroutine save_avrg_flux_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_avrg_flux_sub
    
    module subroutine save_snpsht_flux_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_snpsht_flux_sub
    
    module subroutine save_avrg_temp_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_avrg_temp_sub
    
    module subroutine save_snpsht_temp_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_snpsht_temp_sub
    
    module subroutine save_avrg_velc_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_avrg_velc_sub
    
    module subroutine save_snpsht_velc_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_snpsht_velc_sub
    
    module subroutine save_spectra_velc_sub(this)
      class(T_prepostprocess), intent(in) :: this
    end subroutine save_spectra_velc_sub
  end interface
  
end module prepostprocess
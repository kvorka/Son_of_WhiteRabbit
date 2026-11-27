submodule (prepostprocess) init
  implicit none; contains
  
  module procedure init_prepostprocess_sub
    
    this%jmax = jmax_prepostprocess
    this%nd   = nd_prepostprocess
    this%r_ud = r_ud_prepostprocess

    this%dtime = one / ( avrg_end - avrg_start )
    this%jms   =       this%jmax * ( this%jmax+1 ) / 2 + this%jmax   + 1
    this%jmv   = 3 * ( this%jmax * ( this%jmax+1 ) / 2 + this%jmax ) + 1
    
    this%ndataScal = this%nd * this%jms
    this%ndataVect = this%nd * this%jmv
    
    call this%rad_grid%init_sub( this%nd-1, this%r_ud/(one-this%r_ud), one/(one-this%r_ud) )
    
  end procedure init_prepostprocess_sub
  
end submodule init
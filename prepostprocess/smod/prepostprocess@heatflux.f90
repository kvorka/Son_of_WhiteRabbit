submodule (prepostprocess) heatflux
  implicit none; contains
  
  module procedure save_avrg_flux_sub
    integer                        :: in
    complex(kind=dbl), allocatable :: flux(:), arr(:)
    
    !! Allocate temporal reader arr(jms) and an array for resulting
    !! time-average flux(jms)
    allocate( flux(this%jms), arr(this%jms) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( this%jms, flux )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(in)))//'.dat', this%jms, arr )
      call copy3_carray_sub( this%jms, this%dtime, arr, flux )
    end do
    
    !! Print the time-average into the output file
    call write_2d_file_1_sub( 1, 'flux-averaged.spec', this%jms, flux )
    
    !! Cleaning
    deallocate( flux, arr )
    
  end procedure save_avrg_flux_sub
  
  module procedure save_snpsht_flux_sub
    complex(kind=dbl), allocatable :: flux(:)
    
    !! Allocate an array for storing the temporal data
    allocate( flux(this%jms) )
    
    !! First selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht1)))//'.dat', this%jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht1.spec', this%jms, flux )
    
    !! Second selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht2)))//'.dat', this%jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht2.spec', this%jms, flux )
    
    !! Third selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht3)))//'.dat', this%jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht3.spec', this%jms, flux )
    
    !! Cleaning
    deallocate( flux )
    
  end procedure save_snpsht_flux_sub
  
end submodule heatflux
submodule (outputmod) heatflux
  implicit none; contains
  
  subroutine save_avrg_flux_sub()
    integer                        :: in
    complex(kind=dbl), allocatable :: flux(:), arr(:)
    
    !! Allocate temporal reader arr(jms) and an array for resulting
    !! time-average flux(jms)
    allocate( flux(jms), arr(jms) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( jms, flux )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(in)))//'.dat', jms, arr )
      call copy3_carray_sub( jms, dtime, arr, flux )
    end do
    
    !! Print the time-average into the output file
    call write_2d_file_1_sub( 1, 'flux-averaged.spec', jms, flux )
    
    !! Cleaning
    deallocate( flux, arr )
    
  end subroutine save_avrg_flux_sub
  
  subroutine save_snpsht_flux_sub()
    complex(kind=dbl), allocatable :: flux(:)
    
    !! Allocate an array for storing the temporal data
    allocate( flux(jms) )
    
    !! First selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht1)))//'.dat', jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht1.spec', jms, flux )
    
    !! Second selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht2)))//'.dat', jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht2.spec', jms, flux )
    
    !! Third selected snapshot
    call read_2d_binfile_sub( 7, path_ocean_flux//trim(adjustl(int2str_fn(snpsht3)))//'.dat', jms, flux )
    call write_2d_file_1_sub( 1, 'flux-snpsht3.spec', jms, flux )
    
    !! Cleaning
    deallocate( flux )
    
  end subroutine save_snpsht_flux_sub
  
end submodule heatflux
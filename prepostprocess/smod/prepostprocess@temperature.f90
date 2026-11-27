submodule (prepostprocess) temperature
  implicit none; contains
  
  module procedure save_avrg_temp_sub
    integer                        :: in
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: temp(:), arr(:)
    
    !! Allocate temporal reader arr(jms,nd) and an array for resulting
    !! time-average temp(jms,nd)
    allocate( r(this%nd), temp(this%ndataScal), arr(this%ndataScal) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( this%ndataScal, temp )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(in)))//'.dat', this%ndataScal, arr, this%nd, r )  
      call copy3_carray_sub( this%ndataScal, this%dtime, arr, temp )
    end do
    
    !! Print the time-average into the output file
    call write_3d_file_sub( 1, 'temp-averaged.spec', this%ndataScal, temp, this%nd, r )
    
    !! Cleaning
    deallocate( r, temp, arr )
    
  end procedure save_avrg_temp_sub
  
  module procedure save_snpsht_temp_sub
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: temp(:)
    
    !! Allocate an array for storing the temporal data
    allocate( r(this%nd), temp(this%ndataScal) )
    
    !! First selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht1)))//'.dat', this%ndataScal, temp, this%nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht1.spec', this%ndataScal, temp, this%nd, r )
    
    !! Second selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht2)))//'.dat', this%ndataScal, temp, this%nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht2.spec', this%ndataScal, temp, this%nd, r )
    
    !! Third selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht3)))//'.dat', this%ndataScal, temp, this%nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht3.spec', this%ndataScal, temp, this%nd, r )
    
    !! Cleaning
    deallocate( r, temp )
    
  end procedure save_snpsht_temp_sub
  
end submodule temperature
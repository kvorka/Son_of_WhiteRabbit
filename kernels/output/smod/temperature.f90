submodule (outputmod) temperature
  implicit none; contains
  
  subroutine save_avrg_temp_sub()
    integer                        :: in, ndata
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: temp(:), arr(:)
    
    !! Data size for scalar sht temperature output
    ndata = jms * nd
    
    !! Allocate temporal reader arr(jms,nd) and an array for resulting
    !! time-average temp(jms,nd)
    allocate( r(nd), temp(ndata), arr(ndata) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( ndata, temp )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(in)))//'.dat', ndata, arr, nd, r )  
      call copy3_carray_sub( ndata, dtime, arr, temp )
    end do
    
    !! Print the time-average into the output file
    call write_3d_file_sub( 1, 'temp-averaged.spec', ndata, temp, nd, r )
    
    !! Cleaning
    deallocate( r, temp, arr )
    
  end subroutine save_avrg_temp_sub
  
  subroutine save_snpsht_temp_sub()
    integer                        :: ndata
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: temp(:)
    
    !! Data size for scalar sht temperature output
    ndata = jms * nd
    
    !! Allocate an array for storing the temporal data
    allocate( r(nd), temp(ndata) )
    
    !! First selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht1)))//'.dat', ndata, temp, nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht1.spec', ndata, temp, nd, r )
    
    !! Second selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht2)))//'.dat', ndata, temp, nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht2.spec', ndata, temp, nd, r )
    
    !! Third selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_temp//trim(adjustl(int2str_fn(snpsht3)))//'.dat', ndata, temp, nd, r )
    call write_3d_file_sub( 1, 'temp-snpsht3.spec', ndata, temp, nd, r )
    
    !! Cleaning
    deallocate( r, temp )
    
  end subroutine save_snpsht_temp_sub
  
end submodule temperature
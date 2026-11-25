submodule (outputmod) velocity
  implicit none; contains
  
  subroutine save_avrg_velc_sub()
    integer                        :: in, ndata
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: velc(:), arr(:)
    
    !! Data size for vector sht velocity output
    ndata = jmv * nd
    
    !! Allocate temporal reader arr(jmv,nd) and an array for resulting
    !! time-average velc(jms,nd)
    allocate( r(nd), velc(ndata), arr(ndata) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( ndata, velc )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(in)))//'.dat', ndata, arr, nd, r )
      call copy3_carray_sub( ndata, dtime, arr, velc )
    end do
    
    !! Print the time-average into the output file
    call write_3d_file_sub( 1, 'velc-averaged.spec', ndata, velc, nd, r )
    
    !! Cleaning
    deallocate( r, velc, arr )
    
  end subroutine save_avrg_velc_sub
  
  subroutine save_snpsht_velc_sub()
    integer                        :: ndata
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: velc(:)
    
    !! Data size for scalar sht temperature output
    ndata = jmv * nd
    
    !! Allocate an array for storing the temporal data
    allocate( r(nd), velc(ndata) )
    
    !! First selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht1)))//'.dat', ndata, velc, nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht1.spec', ndata, velc, nd, r )
    
    !! Second selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht2)))//'.dat', ndata, velc, nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht2.spec', ndata, velc, nd, r )
    
    !! Third selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht3)))//'.dat', ndata, velc, nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht3.spec', ndata, velc, nd, r )
    
    !! Cleaning
    deallocate( r, velc )
    
  end subroutine save_snpsht_velc_sub
  
end submodule velocity
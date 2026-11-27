submodule (prepostprocess) velocity
  implicit none; contains
  
  module procedure save_avrg_velc_sub
    integer                        :: in
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: velc(:), arr(:)
    
    !! Allocate temporal reader arr(jmv,nd) and an array for resulting
    !! time-average velc(jms,nd)
    allocate( r(this%nd), velc(this%ndataVect), arr(this%ndataVect) )
    
    !! Initialize the result with zeros
    call zero_carray_sub( this%ndataVect, velc )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(in)))//'.dat', this%ndataVect, arr, this%nd, r )
      call copy3_carray_sub( this%ndataVect, this%dtime, arr, velc )
    end do
    
    !! Print the time-average into the output file
    call write_3d_file_sub( 1, 'velc-averaged.spec', this%ndataVect, velc, this%nd, r )
    
    !! Cleaning
    deallocate( r, velc, arr )
    
  end procedure save_avrg_velc_sub
  
  module procedure save_snpsht_velc_sub
    real(kind=dbl),    allocatable :: r(:)
    complex(kind=dbl), allocatable :: velc(:)
    
    !! Allocate an array for storing the temporal data
    allocate( r(this%nd), velc(this%ndataVect) )
    
    !! First selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht1)))//'.dat', this%ndataVect, velc, this%nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht1.spec', this%ndataVect, velc, this%nd, r )
    
    !! Second selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht2)))//'.dat', this%ndataVect, velc, this%nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht2.spec', this%ndataVect, velc, this%nd, r )
    
    !! Third selected snapshot
    call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(snpsht3)))//'.dat', this%ndataVect, velc, this%nd, r )
    call write_3d_file_sub( 1, 'velc-snpsht3.spec', this%ndataVect, velc, this%nd, r )
    
    !! Cleaning
    deallocate( r, velc )
    
  end procedure save_snpsht_velc_sub
  
  module procedure save_spectra_velc_sub
    integer                        :: in, ir, ijm
    real(kind=dbl),    allocatable :: r(:), power_j1(:,:), power_j0(:,:), power_mj(:,:), p_j1(:), p_j0(:), p_mj(:)
    complex(kind=dbl), allocatable :: arr(:,:)
    
    !! Allocate temporal reader arr(jmv,nd) and an array for resulting
    !! time-average power_j1(jms,nd), no initialization is done here, as
    !! zeros are assigned in powerV procedure
    allocate( r(this%nd),                    &
            & arr(this%jmv,this%nd),         &
            & power_j1(0:this%jmax,this%nd), &
            & power_j0(0:this%jmax,this%nd), &
            & power_mj(0:this%jmax,this%nd)  )
    
    !! Time average the sequence selected for further analysis
    do in = avrg_start, avrg_end
      call read_3d_binfile_sub( 7, path_ocean_velc//trim(adjustl(int2str_fn(in)))//'.dat', this%ndataVect, arr, this%nd, r )
      
      do ir = 1, this%nd
        call powerV_deg_nzon_sub( this%jmax, arr(1,ir), power_j1(0,ir) )
        call powerV_deg_zon_sub( this%jmax, arr(1,ir), power_j0(0,ir) )
        call powerV_ord_sub( this%jmax, arr(1,ir), power_mj(0,ir) )
      end do
    end do
    
    !! Now we need to volume average the power spectra
    allocate( p_j1(0:this%jmax), &
            & p_j0(0:this%jmax), &
            & p_mj(0:this%jmax)  )
    
    do ijm = 0, this%jmax
      p_j1(ijm) = this%rad_grid%intV_fn( power_j1(ijm,:)  )
      p_j0(ijm) = this%rad_grid%intV_fn( power_j0(ijm,:) )
      p_mj(ijm) = this%rad_grid%intV_fn( power_mj(ijm,:) )
    end do
    
    !! Print the time-average into the output file
    call write_2d_file_1_sub( 1, 'velc-spectra-convective.dat', this%jmax+1, p_j1 )
    call write_2d_file_1_sub( 1, 'velc-spectra-azimuthal.dat',  this%jmax+1, p_j0 )
    call write_2d_file_1_sub( 1, 'velc-spectra-orderbased.dat', this%jmax+1, p_mj )
    
    !! Cleaning
    deallocate( r, power_j1, power_j0, arr, p_j1, p_j0, p_mj )
    
  end procedure save_spectra_velc_sub
  
end submodule velocity
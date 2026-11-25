submodule (io) write_file
  implicit none; contains
  
  module procedure write_2d_file_1_sub
    integer :: ijm
    
    open( unit   = filenum,  &
          file   = filepath, &
          status = 'new',    &
          action = 'write'   )
      
      do ijm = 1, narr
        write(filenum,*) ijm, arr(ijm)
      end do
      
    close( filenum )
    
  end procedure write_2d_file_1_sub
  
  module procedure write_3d_file_sub
    integer :: ir
    
    open( unit   = filenum,  &
          file   = filepath, &
          status = 'new',    &
          action = 'write'   )
      
      do ir = 1, nrr
        write(filenum,*) rr(ir), arr(:,ir)
      end do
      
    close( filenum )
    
  end procedure write_3d_file_sub
  
end submodule write_file
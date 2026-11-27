submodule (io) read_file
  implicit none; contains
  
  module procedure read_3d_file_sub
    integer :: ir
    
    open( unit   = filenum,  &
          file   = filepath, &
          status = 'old',    &
          action = 'read'    )
      
      do ir = 1, nrr
        read(filenum,*) rr(ir), arr(:,ir)
      end do
      
    close( filenum )
    
  end procedure read_3d_file_sub
  
end submodule read_file
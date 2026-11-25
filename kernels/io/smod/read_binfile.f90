submodule (io) read_binfile
  implicit none; contains
  
  module procedure read_2d_binfile_sub
    
    open( unit   = filenum,       &
          file   = filepath,      &
          form   = 'unformatted', &
          access = 'stream',      &
          status = 'old',         &
          action = 'read'         )
      
      read(filenum) arr
      
    close( filenum )
    
  end procedure read_2d_binfile_sub
  
  module procedure read_3d_binfile_sub
    
    open( unit   = filenum,       &
          file   = filepath,      &
          form   = 'unformatted', &
          access = 'stream',      &
          status = 'old',         &
          action = 'read'         )
      
      read(filenum) rr, arr
      
    close( filenum )
    
  end procedure read_3d_binfile_sub
  
end submodule read_binfile
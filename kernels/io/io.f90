module io
  use math
  implicit none
  
  interface
    module subroutine write_2d_binfile_sub(filenum, filepath, narr, arr)
      integer,           intent(in) :: filenum, narr
      character(len=*),  intent(in) :: filepath
      complex(kind=dbl), intent(in) :: arr(narr)
    end subroutine write_2d_binfile_sub
    
    module subroutine write_3d_binfile_sub(filenum, filepath, narr, arr, nrr, rr)
      integer,           intent(in) :: filenum, narr, nrr
      character(len=*),  intent(in) :: filepath
      complex(kind=dbl), intent(in) :: arr(narr)
      real(kind=dbl),    intent(in) :: rr(nrr)
    end subroutine write_3d_binfile_sub
    
    module subroutine read_2d_binfile_sub(filenum, filepath, narr, arr)
      integer,           intent(in)  :: filenum, narr
      character(len=*),  intent(in)  :: filepath
      complex(kind=dbl), intent(out) :: arr(narr)
    end subroutine read_2d_binfile_sub
    
    module subroutine read_3d_binfile_sub(filenum, filepath, narr, arr, nrr, rr)
      integer,           intent(in)  :: filenum, narr, nrr
      character(len=*),  intent(in)  :: filepath
      complex(kind=dbl), intent(out) :: arr(narr)
      real(kind=dbl),    intent(out) :: rr(nrr)
    end subroutine read_3d_binfile_sub
    
    module subroutine write_2d_file_1_sub(filenum, filepath, narr, arr)
      integer,           intent(in) :: filenum, narr
      character(len=*),  intent(in) :: filepath
      complex(kind=dbl), intent(in) :: arr(narr)
    end subroutine write_2d_file_1_sub
    
    module subroutine read_3d_file_sub(filenum, filepath, narr, arr, nrr, rr)
      integer,           intent(in)  :: filenum, narr, nrr
      character(len=*),  intent(in)  :: filepath
      complex(kind=dbl), intent(out) :: arr(narr/nrr,nrr)
      real(kind=dbl),    intent(out) :: rr(nrr)
    end subroutine read_3d_file_sub
    
    module subroutine write_3d_file_sub(filenum, filepath, narr, arr, nrr, rr)
      integer,           intent(in) :: filenum, narr, nrr
      character(len=*),  intent(in) :: filepath
      complex(kind=dbl), intent(in) :: arr(narr/nrr,nrr)
      real(kind=dbl),    intent(in) :: rr(nrr)
    end subroutine write_3d_file_sub
  end interface
  
end module io
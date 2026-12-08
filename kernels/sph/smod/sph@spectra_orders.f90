submodule (sph) spectra_orders
  implicit none; contains
  
  module procedure powerV_ord_sub
    integer        :: im, ij, il, ijm0
    real(kind=dbl) :: vp
    
    !! Order zero first, because there is only l=j+1 for this
    !! case and the memory would go SIGSEGV
    im = 0
      vp = zero
      
      do ij = 0, np
        ijm0 = jml(ij,0,1)
        
        vp = vp + cajml(ijm0)%re**2 + cajml(ijm0)%im**2
      end do
      
      cjm(0) = vp
    
    !! Higher orders
    do im = 1, np
      vp = zero
      
      do ij = im, np
        ijm0 = jml(ij,im,0)
        
        !$omp simd reduction (+:vp)
        do il = -1, 1
          vp = vp + cajml(ijm0+il)%re**2 + cajml(ijm0+il)%im**2
        end do
      end do
      
      cjm(im) = vp
    end do
    
  end procedure powerV_ord_sub
  
end submodule spectra_orders
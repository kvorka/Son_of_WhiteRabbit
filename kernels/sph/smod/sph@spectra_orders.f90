submodule (sph) spectra_orders
  implicit none; contains
  
  module procedure powerV_ord_sub
    integer        :: im, ij, ijm0
    real(kind=dbl) :: vp
    
    !! Order zero first, because there is only l=j+1 for this
    !! case and the memory would go SIGSEGV
    im = 0
      vp = zero
      
      !$omp simd reduction (+:vp)
      do ij = 0, np
        ijm0 = jml(ij,0,0)
        
        vp = vp + cajml(ijm0+1)%re**2 + cajml(ijm0+1)%im**2
      end do
      
      cjm(0) = vp
    
    !! Higher orders
    do im = 1, np
      vp = zero
      
      !$omp simd reduction (+:vp)
      do ij = im, np
        ijm0 = jml(ij,im,0)
        
        vp = vp + cajml(ijm0-1)%re**2 + cajml(ijm0-1)%im**2 + &
                & cajml(ijm0  )%re**2 + cajml(ijm0  )%im**2 + &
                & cajml(ijm0+1)%re**2 + cajml(ijm0+1)%im**2
      end do
      
      cjm(im) = vp
    end do
    
  end procedure powerV_ord_sub
  
end submodule spectra_orders
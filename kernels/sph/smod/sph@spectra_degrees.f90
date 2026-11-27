submodule (sph) spectra_degrees
  implicit none; contains
  
  module procedure powerV_deg_nzon_sub
    integer        :: ij, iml, ij00
    real(kind=dbl) :: vp
    
    cjm(0) = zero
    
    do ij = 1, np
      ij00 = jml(ij,0,0)
      
      vp = zero
      
      !$omp simd reduction (+:vp)
      do iml = 2, 3*ij+1
        vp = vp + 2 * ( cajml(ij00+iml)%re**2 + cajml(ij00+iml)%im**2 )
      end do
      
      cjm(ij) = vp
    end do
    
  end procedure powerV_deg_nzon_sub
  
  module procedure powerV_deg_zon_sub
    integer :: ij, iml, ij00
    
    !ij = 0
      !im = 0; il = 1
        cjm(0) = zero
    
    !$omp simd
    do ij = 1, np
      ij00 = jml(ij,0,0)
      
      cjm(ij) = cajml(ij00-1)%re**2 + &
              & cajml(ij00  )%im**2 + &
              & cajml(ij00+1)%re**2
    end do
    
  end procedure powerV_deg_zon_sub
  
end submodule spectra_degrees
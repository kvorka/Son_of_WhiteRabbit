program OutputOcean
  use prepostprocess
  implicit none
  
  type(T_prepostprocess) :: prepostprocObj
  
  call prepostprocObj%init_sub()
  
  !call prepostprocObj%diag_sub()
  
  !call prepostprocObj%save_snpsht_flux_sub()
  !call prepostprocObj%save_snpsht_temp_sub()
  !call prepostprocObj%save_snpsht_velc_sub()
  
  !call prepostprocObj%save_spectra_flux_sub()
  !call prepostprocObj%save_spectra_temp_sub()
  call prepostprocObj%save_spectra_velc_sub()
  
end program OutputOcean

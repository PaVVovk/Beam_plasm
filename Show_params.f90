subroutine show_parameters(t_counter, time)
	use variables
	use functions
	implicit none
	
    integer, intent(inout) :: t_counter
    real(dp), intent(in) :: time
    integer :: k
    character*4 :: name

    write (name, '(I4.4)') t_counter
    open(11, file = ch_nt0//'output_'//name//'.txt')
	
	write(11, *) 'Time: t = ', time, ' s'
	write(11, *) 'Current: I = ', I_circ, ' A'
	write(11, *) 'Voltage: V = ', V_plasm, ' V'
	
        
    write (11, *) 'r_k',ch,'n_e',ch,'n_i',ch,'potential',ch,'r_half_k',ch,'E_r',ch,'j_e',ch,'j_i',ch,'j_total'
    write (11, 11) r_k(0),ch,n_e_i(0),ch,n_i_i(0),ch,phi(0),ch,0.0_dp,ch,0.0_dp,ch,0.0_dp,ch,0.0_dp,ch,0.0_dp
    do k = 1, M
		write (11, 11) r_k(k),ch,n_e_i(k),ch,n_i_i(k),ch,phi(k),ch,r_half_k(k-1),ch,E_r_i(k-1),ch,j_e(k-1),ch,j_i(k-1),ch,j_tot(k-1)        
	end do
    11 format (1p,E15.6,9(a,E15.6))
        
    close(11)		
    t_counter = t_counter + 1
		
end subroutine show_parameters


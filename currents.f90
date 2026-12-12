subroutine compute_currents(tau, n_e_m, n_i_m, E_r_m, I_m, j_tot_m, j_e_m, j_i_m)
    use variables
    use functions
    implicit none
    real(dp), intent(in) :: tau, n_e_m(0:M), n_i_m(0:M), E_r_m(0:M-1)
    real(dp), intent(out) :: j_tot_m(0:M-1), j_e_m(0:M-1), j_i_m(0:M-1)
    real(dp), intent(out) :: I_m

    real(dp) :: eps_e(0:M-1), eps_i(0:M-1)
    real(dp) :: j_sum
    integer  :: k

    eps_e = epsilon_e(E_r_m)
    eps_i = epsilon_i(E_r_m)
    j_sum = 0.0_dp
    do k = 1, M 
        j_e_m(k-1) = -e*(-D_e*(n_e_m(k) - n_e_m(k-1))/h_k(k-1) - &
        (eps_e(k-1)*n_e_m(k) + (1 - eps_e(k-1))*n_e_m(k-1))*k_e*E_r_m(k-1))
        j_i_m(k-1) = e*(-D_i*(n_i_m(k) - n_i_m(k-1))/h_k(k-1) + &
        (eps_i(k-1)*n_i_m(k) + (1 - eps_i(k-1))*n_i_m(k-1))*k_i*E_r_m(k-1))
        j_tot_m(k-1) = j_e_m(k-1) + j_i_m(k-1) + epsilon0 * (E_r_m(k-1) - E_r_i(k-1)) / tau
		j_sum = j_sum + j_tot_m(k-1)
    end do 

    ! Усреднение по ячейкам + умножение на площадь электродов
    I_m = S * j_sum / M
end subroutine compute_currents

    !Прогонка для электронов

    subroutine solve_electron_continuity(tau,n_e_m1,n_i_im,E_r_im)
    use variables
    use functions 
    implicit none
    real(dp), intent(in) :: tau
    real(dp), intent(in) :: n_i_im(0:M), E_r_im(0:M-1)
    real(dp), intent(out) :: n_e_m1(0:M)

    integer :: k
    real(dp) :: A(1:M), B(0:M), C(0:M), F(0:M)
    real(dp) :: alpha(1:M), beta(1:M)
    real(dp) :: y(0:M), eps_e(0:M-1)

    real(dp) :: sitau, denom
!----------------------------------------------------------------------------------------
    sitau = 1.0_dp/(sigma*tau)
        
    eps_e = epsilon_e(E_r_im)
        
    B(0) = - D_e / (2 * h_k(0)) 
    C(0) = - D_e / (2 * h_k(0)) + k_e * E_r_im(0) * (1.0_dp - eps_e(0)) - v_e / 4.0_dp
    F(0) = 0.0_dp
	
    do k = 1, M-1
        A(k) = D_e / h_k(k-1) - k_e * E_r_im(k-1) * (1.0_dp-eps_e(k-1))
        B(k) = D_e / h_k(k) + k_e * E_r_im(k) * eps_e(k)
        C(k) = h_half_k(k) * (sitau + beta_ei * n_i_im(k)) + D_e * (1.0_dp / h_k(k-1) + 1.0_dp / h_k(k)) &
			   - k_e * (E_r_im(k) * (1.0_dp-eps_e(k)) - E_r_im(k-1) * eps_e(k-1))
        F(k) = h_half_k(k) * (n_e_i(k) / tau + q_ion(k)) + sigm1 * (A(k) * n_e_i(k-1) + B(k) * n_e_i(k+1) &
			   - (C(k) - h_half_k(k) * sitau) * n_e_i(k))
	end do
	
	A(M) = D_e / (2.0_dp * h_k(M-1)) 
    B(M) = 0.0_dp
    C(M) = D_e / (2.0_dp * h_k(M-1)) + k_e * E_r_im(M-1) * eps_e(M-1) + v_e / 4.0_dp
    F(M) = 0.0_dp
     
    ! Метод прогонки

    ! Прямой ход
    alpha(1) = B(0) / C(0)
    beta(1) = F(0) / C(0)
    do k = 1, M-1
        denom = C(k) - alpha(k) * A(k)
        alpha(k+1) = B(k) / denom
        beta(k+1) = (beta(k) * A(k) + F(k)) / denom
    end do
    denom = (beta(M) * A(M) + F(M)) / (C(M) - alpha(M) * A(M))
! Обратный ход
    y(M) = denom
    n_e_m1(M) = y(M) / sigma
    do k = M-1, 0, -1
        y(k) = alpha(k+1) * y(k+1) + beta(k+1)
        n_e_m1(k) = y(k) / sigma
    end do
end subroutine solve_electron_continuity

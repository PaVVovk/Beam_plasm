    !Решение уравнения Пуассона
subroutine solve_poisson(n_e_m1, n_i_m1, E_r_m1, phi_m, V_plasm_m)
    use variables
    implicit none
    real(dp), intent(in) :: n_e_m1(0:M), n_i_m1(0:M)
    real(dp), intent(in) :: V_plasm_m
    real(dp), intent(out) :: E_r_m1(0:M-1), phi_m(0:M)

    integer :: k
    real(dp) :: A(1:M), B(0:M), C(0:M), F(0:M)
    real(dp) :: alpha(1:M), beta(1:M)

    real(dp) :: denom
!----------------------------------------------------------------------------------------
!
    C(0) = 1.0_dp
    B(0) = 0.0_dp
    F(0) = V_plasm_m

    do k = 1, M-1
        A(k) = 1 / h_k(k-1)
        B(k) = 1 / h_k(k)
        C(k) = A(k) + B(k)
        F(k) = e / epsilon0 * h_half_k(k) * (n_i_m1(k) - n_e_m1(k))
        if (abs(C(k)) > 1.0e30 .or. abs(B(k)) > 1.0e30) then
		    print *, 'EXPLOSION detected at k =', k
		    print *, 'C(k)=', C(k), 'B(k)=', B(k), 'F(k)=', F(k)
			read(*,*)
	    end if 
	end do
	
	A(M) = 0.0_dp
	C(M) = 1.0_dp
    B(M) = 0.0_dp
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
    phi_m(M) = denom
    do k = M-1, 0, -1
        phi_m(k) = alpha(k+1) * phi_m(k+1) + beta(k+1)
        E_r_m1(k) = (phi_m(k) - phi_m(k+1)) / h_k(k)
    end do
    
end subroutine solve_poisson

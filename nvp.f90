program Neville
    implicit none
    real :: x(5) = [1.0, 1.3, 1.6, 1.9, 2.2]
    real :: y(5) = [.7651977, .6200860, .4554022, .2818186, .1103623]
    real :: x_int, result
    integer :: n, i, j
    real, dimension(5, 5) :: q
    n = 5 ! Numero de puntos
    x_int=1.5
    ! Aquí empieza la tabla en como veremos los resultados
    q(:, 1) = y
    
    ! Interpolación de Neville((Algoritmo))
    do i = 2, n
        do j = 2, i
            q(i, j) = ((x_int - x(i - j + 1)) * q(i, j - 1) - (x_int - x(i)) * q(i - 1, j - 1)) / (x(i) - x(i - j + 1))
        end do
    end do
    
    ! Imprimir datos y la tabla de como se verá la interpolacion de  Neville
    print*, 'Interpolacion de Neville:'
    do i = 1, n
        print '(5F8.4)', (q(i, j), j = 1, i)
    end do

end program Neville
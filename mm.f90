program matrices
  implicit none
  integer :: M, N, P, i, j, k
  real, allocatable :: A(:,:), B(:,:), C(:,:)

! poner las entradas de las columnas
  write(*,*) "Introduce el número de filas(M)"
  read(*,*) M
  write(*,*) "Introduce el número de columnas(N)"
  read(*,*) N
  P = 100

! Aqui se guardan los datos de las matrices A y B
  allocate(A(M,N))
  allocate(B(N,P))

! como se arman las matrices A y B
  do i = 1, M
    do j = 1, N
      A(i,j) = (i-1)*N + j
    end do
  end do

  do i = 1, N
    do j = 1, P
      B(i,j) = (i-1)*P + j
    end do
  end do

! Declaración de la matriz C
  allocate(C(M,P))

! Aquí multiplico las matrices que defini
  do i = 1, M
    do j = 1, P
      C(i,j) = 0.0
      do k = 1, N
        C(i,j) = C(i,j) + A(i,k) * B(k,j)
      end do
    end do
  end do

! Aqui sale la matriz resultante
  write(*,*) " matriz resultante :"
  do i = 1, M
    do j = 1, P
      write(*,*) C(i,j)
    end do
  end do

end program matrices

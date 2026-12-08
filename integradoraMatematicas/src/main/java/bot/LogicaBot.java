
package bot;

import java.util.Locale;

public class LogicaBot {

    double tolerancia = 0.000001;
    int maxIteraciones = 500;

// Clase para guardar los resultados
    class Resultado {

        double[] solucion;
        int iteraciones;
        double cambio;
        double residuo;

        boolean convergio;
        boolean errorNumerico;

        double[] historialCambio;
        double[] historialResiduo;

        Resultado(int n) {

            solucion = new double[n];

            historialCambio = new double[maxIteraciones];
            historialResiduo = new double[maxIteraciones];

            iteraciones = 0;
            convergio = false;
            errorNumerico = false;
            cambio = 0;
            residuo = 0;
        }
    }


// metodo de jacobi
    public Resultado jacobi(double[][] matrizA, double[] vector, double[] vectorInicial, double tolerancia, int maxIteraciones) {

        int incognitas = vector.length;
        Resultado resultado = new Resultado(incognitas);
        double[] x = new double[incognitas];
        double[] anteriorIteracion = new double[incognitas];
        double[] nuevaIteracion = new double[incognitas];

// se copia el vector inicial
        for (int i = 0; i < incognitas; i++) {
            x[i] = vectorInicial[i];
        }

//iteraciones
        for (int k = 0; k < maxIteraciones; k++) {

// Se guardan los valores iniciales
            for (int i = 0; i < incognitas; i++) {
                anteriorIteracion[i] = x[i];
            }

// se calculan los nuevos valores
            for (int i = 0; i < incognitas; i++) {

                double suma = 0;

                for (int j = 0; j < incognitas; j++) {

                    if (j != i) {
                        suma += matrizA[i][j] * anteriorIteracion[j];
                    }
                }

                nuevaIteracion[i] = (vector[i] - suma) / matrizA[i][i];
            }

//  se actualiza el vector 
            for (int i = 0; i < incognitas; i++) {
                x[i] = nuevaIteracion[i];
            }

// se comprueban los valores numericos
            boolean valido = true;

            for (int i = 0; i < incognitas; i++) {

                if (!Double.isFinite(x[i])) {
                    valido = false;
                }
            }

            if (!valido) {
                resultado.errorNumerico = true;
                break;
            }

//se calcula el cambio y el residuo 
            double cambio = calcularCambio(x, anteriorIteracion);
            double residuo = calcularResiduo(matrizA, vector, x);

            if (!Double.isFinite(cambio) || !Double.isFinite(residuo)) {
                resultado.errorNumerico = true;
                break;
            }

            resultado.iteraciones = k + 1;

            resultado.historialCambio[k] = cambio;
            resultado.historialResiduo[k] = residuo;

            resultado.cambio = cambio;
            resultado.residuo = residuo;

// Se comprueba la converjencia 
            if (cambio < tolerancia && residuo < tolerancia) {

                resultado.convergio = true;
                break;
            }
        }

//Guardar la solucion         
        for (int i = 0; i < incognitas; i++) {
            resultado.solucion[i] = x[i];
        }

        return resultado;
    } // aqui t4ermina jacobi


// metodo de gauss seidel
    public Resultado gaussSeidel(double[][] matrizA, double[] vectorResultados, double[] vectorInicial, double tolerancia, int maxIteraciones) {

        int incognitas = vectorResultados.length;

        Resultado resultado = new Resultado(incognitas);

        double[] vectorActual = new double[incognitas];
        double[] vectorAnterior = new double[incognitas];

        // sse copia el vector inicial
        for (int i = 0; i < incognitas; i++) {
            vectorActual[i] = vectorInicial[i];
        }

        // iteraciones
        for (int k = 0; k < maxIteraciones; k++) {

            //guardar los valores anteriores
            for (int i = 0; i < incognitas; i++) {
                vectorAnterior[i] = vectorActual[i];
            }

            // actualizar los valores 
            for (int i = 0; i < incognitas; i++) {

                double suma = 0;

                for (int j = 0; j < incognitas; j++) {

                    if (j != i) {
                        suma += matrizA[i][j] * vectorActual[j];
                    }
                }

                // ACTUALIZAR INMEDIATAMENTE
                vectorActual[i] = (vectorResultados[i] - suma) / matrizA[i][i];
            }

// comprobar los valores numericos
            boolean valido = true;

            for (int i = 0; i < incognitas; i++) {

                if (!Double.isFinite(vectorActual[i])) {
                    valido = false;
                }
            }

            if (!valido) {
                resultado.errorNumerico = true;
                break;
            }

// calcular el cambio y el residuo
            double cambio = calcularCambio(vectorActual, vectorAnterior);
            double residuo = calcularResiduo(matrizA, vectorResultados, vectorActual);

            if (!Double.isFinite(cambio) || !Double.isFinite(residuo)) {
                resultado.errorNumerico = true;
                break;
            }

            resultado.iteraciones = k + 1;

            resultado.historialCambio[k] = cambio;
            resultado.historialResiduo[k] = residuo;

            resultado.cambio = cambio;
            resultado.residuo = residuo;

//comprobar la convergencia
            if (cambio < tolerancia && residuo < tolerancia) {

                resultado.convergio = true;
                break;
            }
        }

// se guarda la solucion
        for (int i = 0; i < incognitas; i++) {
            resultado.solucion[i] = vectorActual[i];
        }

        return resultado;
    }



//Calcular el cambio maximo
    public double calcularCambio(double[] x, double[] anterior) {

        double mayor = 0;

        for (int i = 0; i < x.length; i++) {

            double diferencia = Math.abs(x[i] - anterior[i]);

            if (diferencia > mayor) {
                mayor = diferencia;
            }
        }

        return mayor;
    }

//Calcular el residuo maximo 
    public double calcularResiduo(double[][] A, double[] b, double[] x) {

        double mayor = 0;

        for (int i = 0; i < b.length; i++) {

            double suma = 0;

            for (int j = 0; j < x.length; j++) {
                suma += A[i][j] * x[j];
            }

            double residuo = Math.abs(b[i] - suma);

            if (residuo > mayor) {
                mayor = residuo;
            }
        }

        return mayor;
    }
//muestra los resultados del programa
    public String mostrarResultados(String nombre, Resultado r) {

        String texto = "";

        texto += "METODO: " + nombre + "\n\n";

        texto += "Solucion:\n";

        for (int i = 0; i < r.solucion.length; i++) {

            texto += "x" + (i + 1) + " = ";

            texto += String.format(Locale.US, "%.8f", r.solucion[i]);

            texto += "\n";
        }

        texto += "\nIteraciones: " + r.iteraciones;

        texto += "\nCambio maximo: " + r.cambio;

        texto += "\nResiduo maximo: " + r.residuo;
        if (r.errorNumerico) {

            texto += "\nEstado: ERROR NUMERICO";

        } else if (r.convergio) {

            texto += "\nEstado: CONVERGENCIA ALCANZADA";

        } else {

            texto += "\nEstado: NO SE ALCANZO LA TOLERANCIA";
        }


        texto += "\n\nHISTORIAL DE ITERACIONES\n";

        texto += "Iteracion | Cambio maximo | Residuo maximo\n";

        for (int i = 0; i < r.iteraciones; i++) {

            if (i == 0 || (i + 1) % 10 == 0 || i == r.iteraciones - 1) {

                texto += (i + 1) + " | ";

                texto += String.format(Locale.US, "%.8f",
                        r.historialCambio[i]);

                texto += " | ";

                texto += String.format(Locale.US, "%.8f",
                        r.historialResiduo[i]);

                texto += "\n";
            }
        }

        return texto;
    }

//Primer mensaje que da el bot 
    public String instrucciones() {

        return "BOT DE METODOS NUMERICOS\n\n"+ "Resuelve sistemas de ecuaciones mediante "
                + "los metodos Jacobi y Gauss-Seidel.\n\n"+ "FORMATO DE ENTRADA:\n"
                + "1. Escribe el tamaño de la matriz.\n"+ "2. Escribe cada fila de la matriz A separando "
                + "los valores con comas.\n"+ "3. Finalmente escribe el vector b.\n\n"
                + "EJEMPLO:\n"
                + "3\n"
                + "10,2,1\n"
                + "1,10,2\n"
                + "2,1,10\n"
                + "13,13,13\n\n"
                + "Se calcularan los resultados de ambos metodos.";
    }


// metodo principal del chay bot
    public String responder(String mensaje) {

        if (mensaje == null || mensaje.trim().isEmpty()) {
            return instrucciones();
        }

        if (mensaje.equalsIgnoreCase("hola") ||mensaje.equalsIgnoreCase("/start") ||mensaje.equalsIgnoreCase("/ayuda")) {
            return instrucciones();
        }

        try {

            String[] lineas = mensaje.trim().split("\\r?\\n");

            int n = Integer.parseInt(lineas[0].trim());

            if (n <= 0 || lineas.length != n + 2) {
                return "Error: cantidad de datos incorrecta.";
            }

            double[][] A = new double[n][n];
            double[] b = new double[n];
            double[] x0 = new double[n];

            // leer la matriz A
            for (int i = 0; i < n; i++) {

                String[] valores = lineas[i + 1].split(",", -1);

                if (valores.length != n) {
                    return "Error: cada fila debe tener " + n + " valores.";
                }

                for (int j = 0; j < n; j++) {

                    A[i][j] = Double.parseDouble(valores[j].trim());

                    if (!Double.isFinite(A[i][j])) {
                        return "Error: los valores deben ser numeros validos.";
                    }
                }

                if (A[i][i] == 0) {
                    return "Error: la diagonal principal no puede tener ceros.";
                }
            }

            // leer el vector b
            String[] valoresB = lineas[n + 1].split(",", -1);

            if (valoresB.length != n) {
                return "Error: el vector b debe tener " + n + " valores.";
            }

            for (int i = 0; i < n; i++) {

                b[i] = Double.parseDouble(valoresB[i].trim());

                if (!Double.isFinite(b[i])) {
                    return "Error: los valores de b deben ser numeros validos.";
                }
            }
            for (int i = 0; i < n; i++) {
                x0[i] = 0;
            }

            // ejecutar los metodos
            Resultado resultadoJacobi = jacobi(
                    A, b, x0, tolerancia, maxIteraciones);

            Resultado resultadoGS = gaussSeidel(
                    A, b, x0, tolerancia, maxIteraciones);

            String respuesta = "RESULTADOS DEL SISTEMA\n\n";

            respuesta += mostrarResultados("JACOBI", resultadoJacobi);

            respuesta += "\n---------------------------------\n";

            respuesta += mostrarResultados("GAUSS-SEIDEL", resultadoGS);

            return respuesta;

        } catch (NumberFormatException e) {

            return "Error: ingresa unicamente numeros validos.";

        } catch (Exception e) {

            return "Error: revisa los datos ingresados.";
        }
    }
}
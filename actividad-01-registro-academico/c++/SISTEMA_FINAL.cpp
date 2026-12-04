//============================================================
// SISTEMA DE GESTION ACADEMICA
// VERSION FINAL
// COLEGIO GABINO CHACALTANA HERNANDEZ
//============================================================


#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <iomanip>
#include <windows.h>
#include <commdlg.h>


using namespace std;


//============================================================
// DATOS INSTITUCIONALES
//============================================================


#define INSTITUCION "I.E. Gabino Chacaltana Hernandez"
#define AREA "Ciencias Sociales"
#define DOCENTE "Karim Pacheco"
#define GRADO "5to Secundaria"
#define SECCION "C"
#define PERIODO "Segundo Bimestre 2026"


#define MAX_ESTUDIANTES 100



//============================================================
// ESTRUCTURA ESTUDIANTE
//============================================================


struct Estudiante
{

    string id;

    // Se guarda como texto para conservar ceros iniciales
    string codigo;

    string nombre;


    // Competencias fundamentales

    string C01;
    string C02;
    string C03;


    // Competencias transversales

    string C04;
    string C05;


    // Resultado final

    string nivelFinal;

    string estado;

};



//============================================================
// PROTOTIPOS DE FUNCIONES
//============================================================


void mostrarEncabezado();


string seleccionarArchivo();


bool cargarEstudiantes(
    string archivo,
    Estudiante alumnos[],
    int &cantidad
);


void evaluarEstudiante(
    Estudiante &alumno
);



string determinarNivelFinal(
    Estudiante alumno
);


string determinarEstado(
    string nivel
);


void reporteIndividual(
    Estudiante alumno
);


void reporteGeneral(
    Estudiante alumnos[],
    int cantidad
);


void exportarParaR(
    Estudiante alumnos[],
    int cantidad
);


void crearReporteFinalArchivo(
    Estudiante alumnos[],
    int cantidad
);



//============================================================
// FUNCION PARA LIMPIAR PANTALLA
//============================================================


void limpiarPantalla()
{

    system("cls");

}



//============================================================
// FUNCION ENCABEZADO
//============================================================


void mostrarEncabezado()
{

    cout
    <<"====================================================\n";

    cout
    <<"       SISTEMA DE GESTION ACADEMICA\n";

    cout
    <<"       POR NIVELES DE LOGRO\n";


    cout
    <<"====================================================\n\n";


    cout
    <<"Institucion : "
    <<INSTITUCION
    <<endl;


    cout
    <<"Area        : "
    <<AREA
    <<endl;


    cout
    <<"Docente     : "
    <<DOCENTE
    <<endl;


    cout
    <<"Grado       : "
    <<GRADO
    <<endl;


    cout
    <<"Seccion     : "
    <<SECCION
    <<endl;


    cout
    <<"Periodo     : "
    <<PERIODO
    <<endl;


    cout
    <<"====================================================\n\n";


}

//============================================================
// LIMPIAR TEXTO DEL CSV
//============================================================


string limpiarTexto(string texto)
{

    // Quitar salto de linea \r

    if(texto.length()>0)
    {

        if(texto[texto.length()-1]=='\r')
        {
            texto.erase(
                texto.length()-1,
                1
            );
        }

    }



    // Quitar comillas

    if(texto.length()>=2)
    {

        if(
            texto[0]=='"' &&
            texto[texto.length()-1]=='"'
        )
        {

            texto =
            texto.substr(
                1,
                texto.length()-2
            );

        }

    }


    return texto;

}



//============================================================
// SELECCIONAR ARCHIVO CSV
//============================================================


string seleccionarArchivo()
{

    OPENFILENAME archivo;


    char ruta[260];


    ZeroMemory(
        &archivo,
        sizeof(archivo)
    );


    ZeroMemory(
        ruta,
        sizeof(ruta)
    );


    archivo.lStructSize =
    sizeof(archivo);


    archivo.lpstrFile =
    ruta;


    archivo.nMaxFile =
    sizeof(ruta);


    archivo.lpstrFilter =
    "Archivos CSV\0*.csv\0Todos los archivos\0*.*\0";


    archivo.Flags =
    OFN_PATHMUSTEXIST |
    OFN_FILEMUSTEXIST;



    if(GetOpenFileName(&archivo))
    {

        return string(ruta);

    }



    return "";

}



//============================================================
// CARGAR ESTUDIANTES DESDE CSV
//============================================================


bool cargarEstudiantes(
    string archivoCSV,
    Estudiante alumnos[],
    int &cantidad
)
{

   ifstream archivo;

archivo.open(
    archivoCSV.c_str()
);


    if(!archivo.is_open())
    {

        cout<<"\nERROR: No se pudo abrir el archivo.";

        return false;

    }



    string linea;


    cantidad=0;



    // Saltar encabezado del CSV

    getline(
        archivo,
        linea
    );




    while(
        getline(
            archivo,
            linea
        )
        &&
        cantidad < MAX_ESTUDIANTES
    )
    {


        if(linea.empty())
            continue;



        stringstream datos(linea);



        string id;
        string codigo;
        string nombre;



        getline(
            datos,
            id,
            ','
        );


        getline(
            datos,
            codigo,
            ','
        );


        getline(
            datos,
            nombre
        );



        id =
        limpiarTexto(id);


        codigo =
        limpiarTexto(codigo);


        nombre =
        limpiarTexto(nombre);




        // Validación

        if(
            id.empty()
            ||
            codigo.empty()
            ||
            nombre.empty()
        )
        {

            continue;

        }




        alumnos[cantidad].id =
        id;



        alumnos[cantidad].codigo =
        codigo;



        alumnos[cantidad].nombre =
        nombre;



        alumnos[cantidad].C01="";
        alumnos[cantidad].C02="";
        alumnos[cantidad].C03="";
        alumnos[cantidad].C04="";
        alumnos[cantidad].C05="";


        alumnos[cantidad].nivelFinal="";
        alumnos[cantidad].estado="";



        cantidad++;


    }



    archivo.close();



    return true;


}



//============================================================
// MOSTRAR ESTUDIANTES CARGADOS
//============================================================


void mostrarListaEstudiantes(
    Estudiante alumnos[],
    int cantidad
)
{


    cout<<"\n====================================================\n";

    cout<<"              ESTUDIANTES CARGADOS\n";

    cout<<"====================================================\n\n";



    for(
        int i=0;
        i<cantidad;
        i++
    )
    {

        cout
        <<i+1
        <<" - "
        <<alumnos[i].nombre
        <<endl;

    }



    cout<<"\nTOTAL ESTUDIANTES: "
    <<cantidad
    <<endl;



    cout<<"====================================================\n";


}

//============================================================
// CONVERTIR MAYUSCULAS
//============================================================


string convertirMayuscula(string texto)
{

    for(int i=0;i<texto.length();i++)
    {

        if(texto[i]>='a' &&
           texto[i]<='z')
        {

            texto[i]-=32;

        }

    }


    return texto;

}



//============================================================
// INGRESAR NIVEL DE LOGRO
// AD / A / B / C
//============================================================


string ingresarNivel(string mensaje)
{

    string nivel;



    do
    {

        cout<<mensaje;

        cin>>nivel;


        nivel =
        convertirMayuscula(nivel);



        if(
            nivel!="AD" &&
            nivel!="A" &&
            nivel!="B" &&
            nivel!="C"
        )
        {

            cout<<"\nERROR: Nivel incorrecto.";

            cout<<"\nSolo puede ingresar AD / A / B / C\n";

        }



    }while(
        nivel!="AD" &&
        nivel!="A" &&
        nivel!="B" &&
        nivel!="C"
    );



    return nivel;


}



//============================================================
// REGISTRAR COMPETENCIAS FUNDAMENTALES
//============================================================


void registrarFundamentales(
    Estudiante &alumno
)
{


    cout<<"\n====================================================\n";

    cout<<"        COMPETENCIAS FUNDAMENTALES\n";

    cout<<"====================================================\n";



    cout<<"\nC01 - Construye interpretaciones historicas";


    alumno.C01 =
    ingresarNivel(
        "\nNivel de logro: "
    );




    cout<<"\nC02 - Gestiona responsablemente el espacio";

    cout<<"\ny el ambiente";


    alumno.C02 =
    ingresarNivel(
        "\nNivel de logro: "
    );




    cout<<"\nC03 - Gestiona responsablemente los recursos";

    cout<<"\neconomicos";


    alumno.C03 =
    ingresarNivel(
        "\nNivel de logro: "
    );



}



//============================================================
// REGISTRAR COMPETENCIAS TRANSVERSALES
//============================================================


void registrarTransversales(
    Estudiante &alumno
)
{


    cout<<"\n====================================================\n";

    cout<<"        COMPETENCIAS TRANSVERSALES\n";

    cout<<"====================================================\n";



    cout<<"\nC04 - Se desenvuelve en entornos virtuales";

    cout<<"\ngenerados por las TIC";


    alumno.C04 =
    ingresarNivel(
        "\nNivel de logro: "
    );




    cout<<"\nC05 - Gestiona su aprendizaje";

    cout<<"\nde manera autonoma";


    alumno.C05 =
    ingresarNivel(
        "\nNivel de logro: "
    );


}



//============================================================
// MOSTRAR REVISION DE DATOS
//============================================================


void revisarDatos(
    Estudiante alumno
)
{


    cout<<"\n====================================================\n";

    cout<<"             REVISION DE DATOS\n";

    cout<<"====================================================\n";



    cout<<"\nAlumno: "
    <<alumno.nombre
    <<endl;



    cout<<"\nCOMPETENCIAS FUNDAMENTALES\n";


    cout<<"C01: "
    <<alumno.C01
    <<endl;


    cout<<"C02: "
    <<alumno.C02
    <<endl;


    cout<<"C03: "
    <<alumno.C03
    <<endl;



    cout<<"\nCOMPETENCIAS TRANSVERSALES\n";


    cout<<"C04: "
    <<alumno.C04
    <<endl;


    cout<<"C05: "
    <<alumno.C05
    <<endl;



}



//============================================================
// CONFIRMAR O CORREGIR
//============================================================


bool confirmarEvaluacion()
{

    int opcion;



    do
    {


        cout<<"\n\n";

        cout<<"1. Guardar evaluacion";

        cout<<"\n2. Corregir datos";


        cout<<"\nSeleccione opcion: ";

        cin>>opcion;



        if(
            opcion!=1 &&
            opcion!=2
        )
        {

            cout<<"\nOpcion invalida.";

        }



    }while(
        opcion!=1 &&
        opcion!=2
    );




    if(opcion==1)
    {

        return true;

    }



    return false;


}



//============================================================
// EVALUAR ESTUDIANTE
//============================================================


void evaluarEstudiante(
    Estudiante &alumno
)
{

    bool correcto=false;



    do
    {


        registrarFundamentales(
            alumno
        );


        registrarTransversales(
            alumno
        );



        revisarDatos(
            alumno
        );



        correcto =
        confirmarEvaluacion();



        if(!correcto)
        {

            cout<<"\n====================================";

            cout<<"\nCORRECCION ACTIVADA";

            cout<<"\n====================================\n";

        }



    }while(!correcto);



}


//============================================================
// CONVERTIR NIVEL A VALOR
//============================================================

int convertirValor(string nivel)
{

    if(nivel=="AD")
        return 4;


    else if(nivel=="A")
        return 3;


    else if(nivel=="B")
        return 2;


    else
        return 1;

}



//============================================================
// OBTENER NIVEL FINAL
//============================================================


string obtenerNivelFinal(
    double promedio
)
{

    if(promedio>=3.5)
        return "AD";


    else if(promedio>=2.5)
        return "A";


    else if(promedio>=1.5)
        return "B";


    else
        return "C";


}



//============================================================
// DETERMINAR ESTADO
//============================================================


string determinarEstado(
    string nivel
)
{

    if(
        nivel=="AD" ||
        nivel=="A"
    )
    {

        return "APROBADO";

    }

    else
    {

        return "REQUIERE MEJORA";

    }

}



//============================================================
// PROCESAR RESULTADO FINAL
//============================================================


void procesarAlumno(
    Estudiante &alumno
)
{


    double suma=0;



    suma += convertirValor(alumno.C01);

    suma += convertirValor(alumno.C02);

    suma += convertirValor(alumno.C03);

    suma += convertirValor(alumno.C04);

    suma += convertirValor(alumno.C05);



    double promedio;


    promedio =
    suma / 5.0;



    alumno.nivelFinal =
    obtenerNivelFinal(
        promedio
    );



    alumno.estado =
    determinarEstado(
        alumno.nivelFinal
    );


}

//============================================================
// GUARDAR EVALUACION AUTOMATICAMENTE
//============================================================


void guardarAutomatico(
    Estudiante alumno
)
{

    ofstream archivo;


    archivo.open(
        "respaldo_evaluaciones.csv",
        ios::app
    );



    archivo
    << alumno.id << ";"
    << "\"" << alumno.codigo << "\";"
    << alumno.nombre << ";"
    << alumno.C01 << ";"
    << alumno.C02 << ";"
    << alumno.C03 << ";"
    << alumno.C04 << ";"
    << alumno.C05 << ";"
    << alumno.nivelFinal << ";"
    << alumno.estado
    << endl;



    archivo.close();


}



//============================================================
// DESCRIPCION DEL NIVEL
//============================================================


string descripcionNivel(
    string nivel
)
{

    if(nivel=="AD")
        return "Logro destacado";


    else if(nivel=="A")
        return "Logro esperado";


    else if(nivel=="B")
        return "En proceso";


    else
        return "En inicio";


}



//============================================================
// REPORTE INDIVIDUAL DEL ESTUDIANTE
//============================================================


void reporteIndividual(
    Estudiante alumno
)
{


    string nombreArchivo =
    alumno.nombre + ".txt";



    ofstream archivo;

archivo.open(
    nombreArchivo.c_str()
);



    archivo
    <<"========================================\n";

    archivo
    <<"       REPORTE ACADEMICO INDIVIDUAL\n";

    archivo
    <<"========================================\n\n";



    archivo
    <<"Institucion: "
    <<INSTITUCION
    <<endl;


    archivo
    <<"Area: "
    <<AREA
    <<endl;


    archivo
    <<"Docente: "
    <<DOCENTE
    <<endl;


    archivo
    <<"Grado: "
    <<GRADO
    <<endl;



    archivo
    <<"\nDATOS DEL ESTUDIANTE\n";

    archivo
    <<"----------------------------------------\n";


    archivo
    <<"ID: "
    <<alumno.id
    <<endl;


    archivo
    <<"Codigo: "
    <<alumno.codigo
    <<endl;


    archivo
    <<"Nombre: "
    <<alumno.nombre
    <<endl;




    archivo
    <<"\nCOMPETENCIAS FUNDAMENTALES\n";

    archivo
    <<"----------------------------------------\n";


    archivo
    <<"C01: "
    <<alumno.C01
    <<" - "
    <<descripcionNivel(alumno.C01)
    <<endl;



    archivo
    <<"C02: "
    <<alumno.C02
    <<" - "
    <<descripcionNivel(alumno.C02)
    <<endl;



    archivo
    <<"C03: "
    <<alumno.C03
    <<" - "
    <<descripcionNivel(alumno.C03)
    <<endl;




    archivo
    <<"\nCOMPETENCIAS TRANSVERSALES\n";

    archivo
    <<"----------------------------------------\n";


    archivo
    <<"C04: "
    <<alumno.C04
    <<" - "
    <<descripcionNivel(alumno.C04)
    <<endl;



    archivo
    <<"C05: "
    <<alumno.C05
    <<" - "
    <<descripcionNivel(alumno.C05)
    <<endl;




    archivo
    <<"\nRESULTADO FINAL\n";

    archivo
    <<"----------------------------------------\n";


    archivo
    <<"Nivel final: "
    <<alumno.nivelFinal
    <<" - "
    <<descripcionNivel(alumno.nivelFinal)
    <<endl;


    archivo
    <<"Estado: "
    <<alumno.estado
    <<endl;



    archivo.close();


}



//============================================================
// REPORTE GENERAL DEL AULA
//============================================================


void reporteGeneral(
    Estudiante alumnos[],
    int cantidad
)
{


    int AD=0;
    int A=0;
    int B=0;
    int C=0;


    int aprobados=0;
    int mejora=0;



    for(int i=0;i<cantidad;i++)
    {


        if(alumnos[i].nivelFinal=="AD")
            AD++;


        else if(alumnos[i].nivelFinal=="A")
            A++;


        else if(alumnos[i].nivelFinal=="B")
            B++;


        else
            C++;



        if(alumnos[i].estado=="APROBADO")
            aprobados++;


        else
            mejora++;


    }




    cout<<"\n\n====================================================";

    cout<<"\n           REPORTE GENERAL DEL AULA";

    cout<<"\n====================================================\n";



    cout<<"\nTOTAL ESTUDIANTES: "
    <<cantidad
    <<endl;



    cout<<"\nDISTRIBUCION DE NIVELES\n";


    cout<<"AD - Logro destacado: "
    <<AD
    <<" estudiantes\n";


    cout<<"A - Logro esperado: "
    <<A
    <<" estudiantes\n";


    cout<<"B - En proceso: "
    <<B
    <<" estudiantes\n";


    cout<<"C - En inicio: "
    <<C
    <<" estudiantes\n";




    cout<<"\nRESULTADO FINAL\n";


    cout<<"Aprobados: "
    <<aprobados
    <<" estudiantes\n";


    cout<<"Requieren mejora: "
    <<mejora
    <<" estudiantes\n";



}



//============================================================
// REPORTE FINAL DEL AULA EN ARCHIVO
//============================================================


void crearReporteFinalArchivo(
    Estudiante alumnos[],
    int cantidad
)
{


    ofstream archivo(
        "Reporte_Final_Aula.txt"
    );



    int AD=0;
    int A=0;
    int B=0;
    int C=0;

    int aprobados=0;
    int mejora=0;



    for(int i=0;i<cantidad;i++)
    {

        if(alumnos[i].nivelFinal=="AD")
            AD++;

        else if(alumnos[i].nivelFinal=="A")
            A++;

        else if(alumnos[i].nivelFinal=="B")
            B++;

        else
            C++;



        if(alumnos[i].estado=="APROBADO")
            aprobados++;

        else
            mejora++;

    }




    archivo
    <<"========================================\n";

    archivo
    <<" REPORTE FINAL DEL AULA\n";

    archivo
    <<"========================================\n\n";


    archivo
    <<"Institucion: "
    <<INSTITUCION
    <<endl;


    archivo
    <<"Docente: "
    <<DOCENTE
    <<endl;


    archivo
    <<"Area: "
    <<AREA
    <<endl;



    archivo
    <<"\nTOTAL ESTUDIANTES: "
    <<cantidad
    <<endl;



    archivo
    <<"\nNIVELES DE LOGRO\n";


    archivo
    <<"AD: "
    <<AD
    <<endl;


    archivo
    <<"A: "
    <<A
    <<endl;


    archivo
    <<"B: "
    <<B
    <<endl;


    archivo
    <<"C: "
    <<C
    <<endl;




    archivo
    <<"\nESTADO FINAL\n";


    archivo
    <<"Aprobados: "
    <<aprobados
    <<endl;


    archivo
    <<"Requieren mejora: "
    <<mejora
    <<endl;




    archivo.close();



}



//============================================================
// EXPORTAR RESULTADOS PARA RSTUDIO
//============================================================


void exportarParaR(
    Estudiante alumnos[],
    int cantidad
)
{


    ofstream archivo(
        "resultados_para_R.csv"
    );



    archivo
    <<"ID;"
    <<"Codigo;"
    <<"Nombre;"
    <<"C01;"
    <<"C02;"
    <<"C03;"
    <<"C04;"
    <<"C05;"
    <<"Nivel_Final;"
    <<"Estado"
    <<endl;




    for(int i=0;i<cantidad;i++)
    {


        archivo
        <<alumnos[i].id
        <<";";


        archivo
        <<"\""
        <<alumnos[i].codigo
        <<"\";"
        

        <<alumnos[i].nombre
        <<";"

        <<alumnos[i].C01
        <<";"

        <<alumnos[i].C02
        <<";"

        <<alumnos[i].C03
        <<";"

        <<alumnos[i].C04
        <<";"

        <<alumnos[i].C05
        <<";"

        <<alumnos[i].nivelFinal
        <<";"

        <<alumnos[i].estado
        <<endl;


    }



    archivo.close();



    cout<<"\nArchivo para RStudio creado correctamente.";

}

//============================================================
// PROGRAMA PRINCIPAL
//============================================================


int main()
{


    Estudiante alumnos[MAX_ESTUDIANTES];


    int cantidad=0;



    mostrarEncabezado();




    cout<<"\nSeleccione el archivo de estudiantes..."
        <<endl;



    string archivoCSV;



    archivoCSV =
    seleccionarArchivo();




    if(archivoCSV=="")
    {

        cout<<"\nNo se selecciono ningun archivo.";

        return 0;

    }





    bool cargado =
    cargarEstudiantes(
        archivoCSV,
        alumnos,
        cantidad
    );




    if(!cargado)
    {

        cout<<"\nNo se pudo cargar estudiantes.";

        return 0;

    }




    cout<<"\nArchivo cargado correctamente.";

    cout<<"\nEstudiantes encontrados: "
        <<cantidad
        <<endl;





    mostrarListaEstudiantes(
        alumnos,
        cantidad
    );





    //================================================
    // LIMPIAR RESPALDO ANTERIOR
    //================================================


    ofstream limpiar(
        "respaldo_evaluaciones.csv"
    );


    limpiar.close();





    //================================================
    // EVALUACION DE ESTUDIANTES
    //================================================


    for(
        int i=0;
        i<cantidad;
        i++
    )
    {


        cout<<"\n\n====================================================";

        cout<<"\nEVALUACION ESTUDIANTE "
            <<i+1
            <<" DE "
            <<cantidad;

        cout<<"\n====================================================\n";



        cout<<"\nID: "
            <<alumnos[i].id
            <<endl;



        cout<<"Codigo: "
            <<alumnos[i].codigo
            <<endl;



        cout<<"Nombre: "
            <<alumnos[i].nombre
            <<endl;




        evaluarEstudiante(
            alumnos[i]
        );




        procesarAlumno(
            alumnos[i]
        );




        guardarAutomatico(
            alumnos[i]
        );




        reporteIndividual(
            alumnos[i]
        );



        cout<<"\nEvaluacion registrada correctamente.";

    }





    //================================================
    // REPORTE GENERAL
    //================================================


    reporteGeneral(
        alumnos,
        cantidad
    );




    //================================================
    // REPORTE FINAL EN ARCHIVO
    //================================================


    crearReporteFinalArchivo(
        alumnos,
        cantidad
    );




    //================================================
    // EXPORTAR PARA RSTUDIO
    //================================================


    exportarParaR(
        alumnos,
        cantidad
    );





    cout<<"\n\n====================================================";

    cout<<"\n SISTEMA FINALIZADO CORRECTAMENTE";

    cout<<"\n====================================================\n";



    return 0;

}

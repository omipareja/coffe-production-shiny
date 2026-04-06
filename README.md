# Dashboard de Producción de Café en Colombia

Aplicación Shiny interactiva para el análisis exploratorio de datos de producción de café en Colombia. El dashboard permite visualizar estadísticas, gráficos y tablas dinámicas sobre producción, rendimiento, áreas cosechadas y sembradas por departamento y municipio.

## Estructura del Proyecto

```
shiny/
├── Dockerfile           # Imagen Docker de la aplicación
├── docker-compose.yml   # Orquestación del contenedor
├── server.R             # Lógica del servidor Shiny
├── ui.R                 # Interfaz de usuario
├── global.R             # Carga de datos y funciones auxiliares
├── datos.csv            # Dataset de producción de café
└── www/
    └── custom.css       # Estilos CSS personalizados
```

## Requisitos Previos

- [Docker](https://www.docker.com/get-started) instalado
- [Docker Compose](https://docs.docker.com/compose/install/) instalado

## Ejecutar con Docker Compose

### 1. Construir y levantar el contenedor

```bash
cd shiny
docker-compose up --build
```

### 2. Acceder a la aplicación

Una vez iniciado el contenedor, abrir en el navegador:

```
http://localhost:3838
```

### 3. Comandos útiles

```bash
# Ejecutar en segundo plano
docker-compose up -d --build

# Ver logs
docker-compose logs -f

# Detener el contenedor
docker-compose down

# Reiniciar
docker-compose restart
```

## Puertos

| Puerto | Servicio |
|--------|----------|
| 3838   | Shiny Server |

## Paquetes R Utilizados

- `shiny` - Framework de aplicaciones interactivas
- `shinydashboard` - Plantilla de dashboard
- `tidyverse` - Manipulación de datos
- `janitor` - Limpieza de nombres
- `DT` - Tablas interactivas
- `flextable` - Tablas formateadas
- `stringr` - Manipulación de cadenas

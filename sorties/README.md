la base de données contient quasiment tous les éléments du site

les phrases contenant le mot "appariement" (ou même racine) ont été isolées et collées dans la colonne appariement_phrases pour pouvoir recoder facilement


## Pipeline de construction des données


```mermaid
flowchart LR
    A[Scraping] --> B[Fiches]
    B --> C[Recherche par mot-clé]
    C --> D[resultat_a_encoder.xlsx]
    D --> E[Vérification manuelle]
    E --> F[resultat_a_encoder_PC.xlsx]
    F --> G[Recherche par BERT]
    G --> H[phrases_BERT.xlsx]
    G --> I[resultat_BERT.xlsx]
    H --> J[Vérification manuelle]
    I --> J
    J --> K[resultat_a_encoder_RD.xlsx]

    classDef process fill:#e3f2fd,stroke:#1976d2,color:#000;
    classDef data fill:#e8f5e9,stroke:#2e7d32,color:#000;

    class A,C,E,G,J process;
    class B,D,F,H,I,K data;
```

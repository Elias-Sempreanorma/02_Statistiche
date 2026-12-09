## Struttura della repository

La cartella `02_Statistiche` costituisce la repository Git di Sempreanorma S.r.l.

La repository è suddivisa in cartelle dedicate ai diversi contesti di lavoro, ad esempio `01_5SAN` e `02_Configuratore`, ciascuno associato al relativo branch.

Ogni cartella contiene:

* il progetto R dedicato (`.Rproj`);
* i dati nella cartella `00_Data`;
* il codice R nella cartella `01_Code`;
* gli output prodotti nella cartella `02_Output`.

Quando si cambia progetto o contesto di lavoro, è necessario passare al branch corrispondente prima di aggiungere, modificare, rimuovere o effettuare il commit dei file.

## 5SAN — Aggiungere una macchina alla dashboard

1. Verifica che il coupon sia presente nell'anagrafica 5SAN, che i gateway siano associati alla macchina e che le sigle dei sensori coincidano con `cds` in `public.progetti_componenti_b10d_san`.
2. Aggiungi lo schema in `01_5SAN/00_Data/02_CdS/`. In [`04_mappe.R`](01_5SAN/01_Code/dashboard/04_mappe.R), associa coupon e immagine in `immagini_macchine` e registra dimensioni e coordinate in pixel in `mappa_sensori`. Usa le sigle dell'anagrafica. Pubblica sul branch `01_5SAN`.
3. Su Lightsail, aggiorna il branch e ricostruisci l'immagine Docker.

   ```bash
   cd ~/01_5SAN/01_5SAN &&
   git switch 01_5SAN &&
   git pull --ff-only https://github.com/Elias-Sempreanorma/02_Statistiche.git 01_5SAN &&
   docker compose build shiny
   ```

4. Se il coupon manca da `02_Output/raw_data.rds` su Lightsail, esegui il recupero mirato. Sostituisci `COUPON_MACCHINA` con il coupon effettivo. L'ETL recupera lo storico dei gateway di quel coupon e aggiorna normalmente gli altri. Verifica il conteggio delle misure nel log.

   ```bash
   docker compose run --rm -e SAN_BACKFILL_COUPON=COUPON_MACCHINA etl
   ```

   Se il coupon è già nei raw ma manca da `sensor_count_increment.rds`, esegui `docker compose run --rm etl`. La dashboard popola il menu da `sensor_count_increment.rds`, prodotto dall'ETL completo.

5. Dopo l'ETL, oppure subito dopo il build se il coupon era già disponibile nella dashboard, ricrea i servizi e verifica che nel menu compaiano la macchina e il suo schema.

   ```bash
   docker compose up -d --force-recreate shiny shiny_web web_auth
   ```

Procedura verificata con Zorzetto, Bobinatrice 2 (`LIN-SEMP-1356-9559-9218-0953-233`).

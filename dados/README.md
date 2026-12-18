# Pasta de dados (uso local, nunca vai para o GitHub)

- Coloque aqui os DBF de dengue exportados do SINAN (um por ano de notificação). Para cada ano, vale o arquivo mais recente.
- `base/` guarda a base padronizada por ano, sem nome, endereço, telefone ou CNS. É gerada por `atualizar_painel.R`.
- `backup/` guarda cópias datadas da base do painel Shiny.

Para atualizar o painel, dê dois cliques em `ATUALIZAR_PAINEL.bat` na pasta principal.

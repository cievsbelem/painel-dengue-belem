@echo off
chcp 65001 >nul
title Atualizar Painel da Dengue - Belem
cd /d "%~dp0"

echo ==============================================================
echo  PAINEL DA DENGUE - BELEM ^| Atualizacao semanal
echo ==============================================================
echo.

rem --- Localiza o Rscript (PATH ou instalacao padrao do R) ---
set "RSCRIPT="
where Rscript >nul 2>nul && set "RSCRIPT=Rscript"
if not defined RSCRIPT (
  for /d %%D in ("C:\Program Files\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  echo [ERRO] R nao encontrado. Instale o R ou adicione o Rscript ao PATH.
  goto erro
)

rem --- 1. Traz a versao mais recente do GitHub ---
echo [Git] Sincronizando com o GitHub...
git checkout -- dados_dengue_publico.json 2>nul
git pull --rebase --autostash origin main
if errorlevel 1 (
  echo [ERRO] Nao foi possivel sincronizar com o GitHub. Verifique a internet ou conflitos.
  goto erro
)
echo.

rem --- 2. Processa os DBF da pasta dados\ e gera os indicadores ---
"%RSCRIPT%" atualizar_painel.R %*
if errorlevel 1 goto erro

echo.
echo Revise os numeros acima e o arquivo relatorio_atualizacao.md.
start "" notepad relatorio_atualizacao.md
echo.
choice /C SN /M "Publicar no site agora (S = sim, N = nao)"
if errorlevel 2 goto naopublicado

rem --- 3. Publica apenas arquivos agregados (nunca microdados) ---
git add dados_dengue_publico.json relatorio_atualizacao.md index.html app.js atualizar_painel.R R config config.R README.md ATUALIZAR_PAINEL.bat migrar_historico.R atualizar_dados.R exportar_dados_web.R deploy_shinyapps.R dengue.R .gitignore
git diff --cached --name-only | findstr /I /R "\.dbf$ \.dbc$ dados_historico_dengue\.rds$ ^dados/" >nul
if not errorlevel 1 (
  echo [ERRO LGPD] Ha microdados na lista de envio. Publicacao cancelada.
  git reset >nul
  goto erro
)
git commit -m "Atualizacao dos dados de dengue (%date%)"
git push origin main
if errorlevel 1 goto erro
echo.
echo Publicado. O site atualiza em 1 a 2 minutos:
echo https://cievsbelem.github.io/painel-dengue-belem/
goto fim

:naopublicado
echo Dados atualizados apenas no computador. Nada foi enviado ao site.
goto fim

:erro
echo.
echo *** A atualizacao NAO foi concluida. Leia a mensagem acima. ***

:fim
echo.
pause

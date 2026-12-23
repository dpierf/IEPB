# Testa se a máquina em que roda alcança cada fonte do IEPB. Só bate à porta:
# lê no máximo o começo de cada resposta e não grava dados.
# Funciona no GitHub Actions (Linux) e no Windows.

$curl = if ($env:OS -eq 'Windows_NT') { 'curl.exe' } else { 'curl' }
$mes  = (Get-Date).AddMonths(-3).ToString('yyyyMM')
$ano  = $mes.Substring(0, 4)
$mei  = [Convert]::ToBase64String([Text.Encoding]::ASCII.GetBytes($ano)).Replace('=', '%3d')

# script, fonte, endereço, texto que a resposta precisa ter ('' = basta responder), formulário (se houver)
$fontes = @(
  @('01, 02, 10', 'Banco Central (séries)', 'https://api.bcb.gov.br/dados/serie/bcdata.sgs.22022/dados/ultimos/1?formato=json', 'valor'),
  @('02', 'Banco Central (SCR)', "https://www.bcb.gov.br/pda/desig/scrdata_$ano.zip", 'PK'),
  @('03', 'Previdência (página do BEPS)', 'https://www.gov.br/previdencia/pt-br/assuntos/previdencia-social/Dados-estatisticos-previdencia-social-e-inss/boletins-da-previdencia-social', 'beps'),
  @('03', 'INSS (lista de arquivos)', 'https://dadosabertos.inss.gov.br/api/3/action/package_search?q=indeferidos&rows=1', '"success": *true'),
  @('03', 'INSS (arquivos)', 'https://armazenamento-dadosabertos.s3.sa-east-1.amazonaws.com/PDA_2025_2027/Grupos_de_dados/Dados+quantitativos+de+requerimentos+administrativos+pendentes+de+an%C3%A1lise/PDA_ITEM_10_PEND_202609.csv', ''),
  @('03', 'MDS (Bolsa Família e CadÚnico)', 'https://aplicacoes.mds.gov.br/sagi/servicos/misocial?q=*:*&rows=1&wt=json&fq=anomes_s:202605', 'numFound'),
  @('03', 'MDS (BPC)', 'https://visdata.mds.gov.br/vis/data3/v.php?vsc=z0jbCH', '<html'),
  @('04', 'DataSUS (espelho)', 'https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/SIHSUS/200801_/Dados/RDAC2601.dbc', ''),
  @('04', 'DataSUS (FTP, reserva)', 'ftp://ftp.datasus.gov.br/dissemin/publicos/SIHSUS/', ''),
  @('05', 'Ministério do Trabalho (CAGED, FTP)', "ftp://ftp.mtps.gov.br/pdet/microdados/NOVO%20CAGED/$ano/$mes/", 'CAGEDMOV'),
  @('05', 'Receita Federal (MEI)', "https://www8.receita.fazenda.gov.br/SimplesNacional/Aplicacoes/ATBHE/estatisticasSinac.app/EstatisticasOptantesPorDataMunicipio.aspx?tipoConsulta=2&optanteSimei=&anoConsulta=$mei", '__VIEWSTATE'),
  @('05, 07', 'IBGE (SIDRA)', 'https://apisidra.ibge.gov.br/values/t/7063/n1/all/v/44/p/last/c315/7448', 'Valor'),
  @('06', 'ANEEL', 'https://dadosabertos.aneel.gov.br/dataset/af2cc4e5-5a31-4b39-98d5-d759abaf1b9e/resource/0bb73b5d-b2e1-417d-9873-6de6b2d397d1/download/inadimplencia.csv', 'SigIndicador'),
  @('06', 'ANP (página)', 'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/serie-historica-de-precos-de-combustiveis', 'glp'),
  @('06', 'ANP (arquivos)', 'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/arquivos/shpc/dsas/glp/glp-2026-01.csv', 'Regiao|Revenda'),
  @('07', 'DIEESE (cesta básica)', 'https://www.dieese.org.br/cesta/cidade', 'id=.dados',
    "farinha=true&cidades=8&tipoDado=4&produtos=1&dataInicial=01$ano&dataFinal=02$ano"),
  @('07', 'DIEESE (salário mínimo)', 'https://www.dieese.org.br/analisecestabasica/salarioMinimo.html', 'Sal')
)

$TENTATIVAS = 4
$linhas = foreach ($f in $fontes) {
  $ok = $false; $obs = ''; $arq = [IO.Path]::GetTempFileName()
  for ($t = 1; $t -le $TENTATIVAS -and -not $ok; $t++) {
    if ($t -gt 1) { Start-Sleep -Seconds 4 }
    $extra = if ($f.Count -gt 4) { @('--data', $f[4]) } else { @() }
    $r = & $curl -s -L @extra --globoff -r 0-400000 --connect-timeout 15 --max-time 60 -o $arq -w '%{http_code}' $f[2]
    $erro = $LASTEXITCODE
    $texto = if (Test-Path $arq) { [Text.Encoding]::ASCII.GetString([IO.File]::ReadAllBytes($arq)) } else { '' }
    $respondeu = $erro -eq 0 -and $texto.Length -gt 0 -and $r -match '^(200|206|226|150|000)$'
    $ok  = $respondeu -and ($f[3] -eq '' -or $texto -match $f[3])
    $obs = if ($ok) { "na tentativa $t" } elseif ($respondeu) { 'respondeu, mas sem o conteúdo esperado' } elseif ($erro -ne 0) { "sem conexão (curl $erro)" } else { "recusou (código $r)" }
  }
  Remove-Item $arq -ErrorAction SilentlyContinue
  $marca = if ($ok) { 'OK' } else { 'FALHOU' }
  Write-Host ("{0,-7} {1,-40} {2}" -f $marca, $f[1], $obs)
  [pscustomobject]@{ Ok = $ok; Linha = "| $($f[0]) | $($f[1]) | $(if ($ok) { ':white_check_mark:' } else { ':x:' }) | $obs |" }
}

$bons = @($linhas | Where-Object { $_.Ok }).Count
$resumo = @("## Acesso às fontes do IEPB: $bons de $($fontes.Count)", '', '| Script | Fonte | Acesso | Observação |', '|---|---|---|---|') + $linhas.Linha
Write-Host "`n$bons de $($fontes.Count) fontes acessíveis"
if ($env:GITHUB_STEP_SUMMARY) { $resumo -join "`n" | Out-File $env:GITHUB_STEP_SUMMARY -Append -Encoding utf8 }
exit 0
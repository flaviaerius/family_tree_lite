# Textos do app em inglês e em português. O idioma vem do botão EN | PT da
# navbar (www/i18n.js guarda a escolha no localStorage e manda `input$lang`).
#
# Tudo o que aparece na tela passa por tr(): a UI fixa (navbar, abas, rótulos)
# é trocada pelo JS a partir de `data-i18n`, e o resto é redesenhado pelo
# servidor porque depende de `lang()`. As funções de R/ recebem `lang` com
# padrão "pt", o idioma em que os testes foram escritos; o app sempre passa o
# idioma da sessão.
#
# Placeholders são `{nome}`. Chaves com plural têm as variantes `.one` e
# `.other` (ver tr_n). Entradas com HTML são usadas com tr_html().

LANGS <- c("en", "pt")

I18N <- list(
  en = list(
    # --- UI fixa (trocada no navegador por www/i18n.js) ---
    "app.title" = "Family Tree",
    "nav.tree" = "Tree",
    "nav.stats" = "Analytics",
    "nav.kin" = "Kinship",
    "nav.load" = "Load data",
    "nav.help" = "How to use",
    "search.label" = "Search for a person",
    "kin.person1" = "Person 1",
    "kin.person2" = "Person 2",
    "kin.placeholder" = "Type a name",
    "kin.swap" = "Swap the two people",
    "modal.close" = "Close",

    # --- Carregamento ---
    "load.error_notification" = "Error reading CSV: {msg}",
    "load.people.one" = "{n} person loaded",
    "load.people.other" = "{n} people loaded",
    "load.photos.one" = "{n} photo",
    "load.photos.other" = "{n} photos",
    "err.missing_cols" = "Missing required columns: {cols}",
    "err.duplicated" = "Duplicated full names: {names}",
    "gen.filled.one" = "1 generation computed from the tree (mother, father and partner)",
    "gen.filled.other" = "{n} generations computed from the tree (mother, father and partner)",
    "gen.divergent" = "Generation differs from the one computed from the tree (the sheet's value is kept): ",
    "gen.divergent_item" = "{name} ({given} in the sheet, {computed} from the tree)",
    "gen.divergent_more" = "and {n} more",
    "status.error" = "Error: {msg}",
    "status.empty" = "Load a CSV to draw the tree.",
    "status.loaded.one" = "{n} person loaded.",
    "status.loaded.other" = "{n} people loaded.",
    "status.loaded_pending" = "{n} people loaded ({k} co-parents mentioned but without a row in the sheet yet).",
    "tree.empty" = "Click Load data to get started.",
    "panel.empty" = "Click <b>Load data</b>, in the top bar, to choose the CSV (or use the example).",

    # --- Aba de análises ---
    "stats.people" = "People",
    "stats.nuclei.one" = "{n} branch",
    "stats.nuclei.other" = "{n} branches",
    "stats.generations" = "Generations",
    "stats.alive_deceased" = "{alive} living · {dead} deceased",
    "stats.mean_age" = "Mean age (living)",
    "stats.years" = "{n} years",
    "stats.age_detail" = "among {n} living people",
    "stats.age_death" = " · at death: {age} years ({n})",
    "stats.women" = "Women",
    "stats.women_n.one" = "{n} woman",
    "stats.women_n.other" = "{n} women",
    "stats.men" = "Men",
    "stats.men_n.one" = "{n} man",
    "stats.men_n.other" = "{n} men",
    "stats.sex_unknown_n" = "{n} with no sex given",
    "stats.sec_gender" = "Gender",
    "stats.sec_generation" = "Generation",
    "stats.chart_by_gen" = "People per generation",
    "stats.chart_sex_nucleus" = "Female/male ratio per branch",
    "stats.chart_by_nucleus" = "People per branch",
    "stats.chart_gens_nucleus" = "Generations in each branch",
    "stats.chart_age_nucleus" = "Ages per branch (living people)",
    "stats.footnote" = paste0(
      "Only family members are counted: the founders (the oldest generation) ",
      "and their descendants. Partners and parents mentioned without a row of ",
      "their own are left out. Anyone without <code>death_date</code> is ",
      "considered alive."
    ),

    # --- Gráficos ---
    "sex.F" = "Female",
    "sex.M" = "Male",
    "sex.unknown" = "Not given",
    "nucleus.none" = "No branch",
    "plot.no_generation" = "No one with a generation filled in.",
    "plot.no_ages" = "No living person with a birth year to compute ages.",
    "plot.hover_gen" = "<b>%{x} generation</b>",
    "plot.axis_gen" = "Generation",
    "plot.axis_people" = "People",
    "plot.hover_people" = "<b>%{y}</b><br>%{x} people<extra></extra>",
    "plot.gens.one" = "{n} generation",
    "plot.gens.other" = "{n} generations",
    "plot.gen_only" = "only in the {g}",
    "plot.gen_span" = "from the {from} to the {to}",
    "plot.whole_family" = "Whole family",
    "plot.axis_age" = "Age (years)",
    "plot.hover_age" = "<b>%{text}</b><br>%{x} years old<extra></extra>",
    "plot.min" = "min. {n}",
    "plot.max" = "max. {n}",
    "tree.nucleus_hover" = "Branch: {nucleus}",
    "tree.family" = "Family",
    "tree.not_recorded" = "Not recorded",
    "tree.ph_anon" = "<i>Person not recorded yet</i>",
    "tree.ph_named" = "<i>no row in the sheet yet</i>",
    "focused.not_found" = "Person not found",
    "role.partner" = "Partner",
    "role.partner_former" = "Partner (former)",
    "role.mother" = "Mother",
    "role.father" = "Father",
    "role.son" = "Son",
    "role.daughter" = "Daughter",
    "role.child" = "Child",
    "dates.present" = "Present",

    # --- Cartão da pessoa ---
    "card.born" = "Born: {date}",
    "card.died" = "Died: {date}",
    "card.nucleus_gen" = "{nucleus} - generation {gen}",
    "card.mother" = "Mother:",
    "card.father" = "Father:",
    "card.partner" = "Partner:",
    "card.children" = "Children:",
    "card.open_title" = "See this person's tree",
    "card.cta" = "View this person's tree",
    "card.not_recorded_f" = "not recorded",
    "card.not_recorded_m" = "not recorded",
    "card.not_recorded_x" = "not recorded",
    "card.no_row" = "{name} (no row yet)",

    # --- Aniversários ---
    "bday.title" = "Birthdays",
    "bday.today" = "today",
    "bday.open" = "See this person's card",
    "bday.gen" = "{g} generation",
    "bday.spouse_of" = "spouse of {name}",
    "bday.turning" = " · turns {n}",
    "bday.remove_aria" = "Remove the birthdays card",
    "bday.remove" = "Remove",
    "bday.prev" = "Previous month",
    "bday.next" = "Next month",
    "bday.back" = "Back to the current month",
    "bday.month_year" = "{month} {year}",
    "bday.none" = "No one in the family has a birthday in {month}.",

    # --- Parentesco ---
    "kin.choose_two" = "Choose two people to see how they are related.",
    "kin.same" = "Both boxes hold the same person. Choose someone else to compare.",
    "kin.none" = "There is no kinship recorded in the sheet between {a} and {b}.",
    "kin.sentence" = "{a} is {b}'s {term}{side}.",
    "kin.side.mother" = ", on the mother's side",
    "kin.side.father" = ", on the father's side",
    "kin.no_record" = "not recorded",
    "kin.and" = "and",
    "kin.common" = "Common ancestors: ",
    "kin.civil" = "Civil Code: ",
    "kin.degree" = "{degree}",
    "kin.affinity" = "Kinship by marriage: there is no common ancestor.",
    "kin.path" = "Path in the tree",
    "kin.edge.up" = "parent of the previous person",
    "kin.edge.down" = "child of the previous person",
    "kin.edge.spouse" = "spouse of the previous person",

    # --- Modal de entrada ---
    "welcome.format" = "CSV and photo format",
    "welcome.view" = "View tree",
    "welcome.csv_label" = "1. Choose the family CSV",
    "welcome.browse" = "Browse...",
    "welcome.no_file" = "No file selected",
    "welcome.photos_label" = "2. Photos (optional): choose the folder",
    "welcome.choose_folder" = "Choose folder...",
    "welcome.no_folder" = "No folder selected",
    "welcome.photos_hint" = paste0(
      "File names must match the CSV's <code>image_file</code> column. ",
      "Photos stay in this session only."
    ),
    "welcome.or" = "or",
    "welcome.example" = "Use example CSV",

    # --- Modal "Como usar" ---
    "help.title" = "How to build your tree",
    "help.back" = "Back",
    "help.intro" = paste0(
      "The app draws the tree from a <strong>CSV</strong> file with one row ",
      "per person. Photos are <strong>optional</strong>: without them, each ",
      "person shows the initial of their name."
    ),
    "help.sec_csv" = "1. The CSV",
    "help.csv_intro" = "Comma-separated, UTF-8 encoded (so accents work), with these column names in the first row:",
    "help.required" = "required",
    "help.optional" = "optional",
    "help.col.name" = "Full name. It is the key: it must be unique, and mother, father and partner are linked through it.",
    "help.col.sex" = "<code>M</code> or <code>F</code>.",
    "help.col.generation" = paste0(
      "Integer: 1 for the oldest generation, 2 for their children, and so on. ",
      "Empty: computed from the tree — a child is one generation below their ",
      "mother and father, and partners share a generation."
    ),
    "help.col.nucleus" = "Name of the family branch. It sets the person's color in the drawing.",
    "help.col.birth_date" = paste0(
      "Date of birth, full (<code>DD/MM/YYYY</code>) or just the year ",
      "(<code>YYYY</code>). With the full date, the person shows up in the ",
      "month's birthdays."
    ),
    "help.col.short_name" = "How the name appears inside the circle. Empty: the first name is used.",
    "help.col.death_date" = paste0(
      "Date of death, also <code>DD/MM/YYYY</code> or <code>YYYY</code>. ",
      "Empty: the person is considered alive."
    ),
    "help.col.mother_name" = "Mother's full name, exactly as written in her name column.",
    "help.col.father_name" = "Father's full name, same as above.",
    "help.col.partner_name" = "Partner's full name, same as above.",
    "help.col.image_file" = "Photo file name, with extension (<code>maria.jpg</code>). See item 2.",
    "help.csv_notes" = paste0(
      "Empty cells can be left blank or written as <code>NA</code>. A mother, ",
      "father or partner mentioned without a row of their own is not a ",
      "problem: the app creates the missing entry so the branch isn't left ",
      "loose. If two siblings share an unknown mother — different from a third ",
      "sibling's mother — write <code>placeholder_1</code> for both and ",
      "<code>placeholder_2</code> for the other."
    ),
    "help.sec_example" = "Example",
    "help.sec_photos" = "2. Photos (if you want)",
    "help.photos_1" = "Formats: <strong>JPG</strong> or <strong>PNG</strong>.",
    "help.photos_2" = paste0(
      "Each file name must match the CSV's <code>image_file</code> column ",
      "(upper and lower case don't matter). People without a matching photo ",
      "show the initial of their name."
    ),
    "help.photos_3" = "You choose the <strong>whole folder</strong> at once, not file by file.",
    "help.photos_4" = "Each photo is cropped to a circle automatically. Square pictures with the face in the center work best.",
    "help.photos_5" = paste0(
      "<strong>Photos stay in this session only:</strong> they are kept in a ",
      "temporary folder, never published, and deleted when you close the app."
    ),
    "help.sec_nav" = "3. Navigating",
    "help.nav_1" = "Click a person in the tree (or search for their name) to open their card in the sidebar.",
    "help.nav_2" = "Click the card to see that person's own tree, with parents, partner and children."
  ),

  pt = list(
    "app.title" = "Árvore Genealógica",
    "nav.tree" = "Árvore",
    "nav.stats" = "Análises",
    "nav.kin" = "Parentesco",
    "nav.load" = "Carregar dados",
    "nav.help" = "Como usar",
    "search.label" = "Buscar pessoa",
    "kin.person1" = "Pessoa 1",
    "kin.person2" = "Pessoa 2",
    "kin.placeholder" = "Digite um nome",
    "kin.swap" = "Trocar as duas pessoas",
    "modal.close" = "Fechar",

    "load.error_notification" = "Erro ao ler CSV: {msg}",
    "load.people.one" = "{n} pessoa carregada",
    "load.people.other" = "{n} pessoas carregadas",
    "load.photos.one" = "{n} foto",
    "load.photos.other" = "{n} fotos",
    "err.missing_cols" = "Colunas obrigatórias em falta: {cols}",
    "err.duplicated" = "Nomes completos duplicados: {names}",
    "gen.filled.one" = "1 geração calculada pela árvore (mãe, pai e cônjuge)",
    "gen.filled.other" = "{n} gerações calculadas pela árvore (mãe, pai e cônjuge)",
    "gen.divergent" = "Geração diferente da calculada pela árvore (vale a da planilha): ",
    "gen.divergent_item" = "{name} ({given} na planilha, {computed} pela árvore)",
    "gen.divergent_more" = "e mais {n}",
    "status.error" = "Erro: {msg}",
    "status.empty" = "Carregue um CSV para gerar a árvore.",
    "status.loaded.one" = "{n} pessoa carregada.",
    "status.loaded.other" = "{n} pessoas carregadas.",
    "status.loaded_pending" = "{n} pessoas carregadas ({k} co-genitores citados ainda sem ficha na planilha).",
    "tree.empty" = "Clique em Carregar dados para começar.",
    "panel.empty" = "Clique em <b>Carregar dados</b>, na barra superior, para escolher o CSV (ou usar o exemplo).",

    "stats.people" = "Pessoas",
    "stats.nuclei.one" = "{n} núcleo",
    "stats.nuclei.other" = "{n} núcleos",
    "stats.generations" = "Gerações",
    "stats.alive_deceased" = "{alive} vivos · {dead} falecidos",
    "stats.mean_age" = "Idade média (vivos)",
    "stats.years" = "{n} anos",
    "stats.age_detail" = "entre {n} pessoas vivas",
    "stats.age_death" = " · ao falecer: {age} anos ({n})",
    "stats.women" = "Mulheres",
    "stats.women_n.one" = "{n} mulher",
    "stats.women_n.other" = "{n} mulheres",
    "stats.men" = "Homens",
    "stats.men_n.one" = "{n} homem",
    "stats.men_n.other" = "{n} homens",
    "stats.sex_unknown_n" = "{n} sem sexo informado",
    "stats.sec_gender" = "Gênero",
    "stats.sec_generation" = "Geração",
    "stats.chart_by_gen" = "Pessoas por geração",
    "stats.chart_sex_nucleus" = "Proporção feminino/masculino por núcleo",
    "stats.chart_by_nucleus" = "Pessoas por núcleo",
    "stats.chart_gens_nucleus" = "Gerações em cada núcleo",
    "stats.chart_age_nucleus" = "Idades por núcleo (pessoas vivas)",
    "stats.footnote" = paste0(
      "Contam só as pessoas da família: os fundadores (a geração mais antiga) ",
      "e seus descendentes. Cônjuges e pais citados sem linha própria ficam ",
      "de fora. Quem não tem <code>death_date</code> é considerado vivo."
    ),

    "sex.F" = "Feminino",
    "sex.M" = "Masculino",
    "sex.unknown" = "Não informado",
    "nucleus.none" = "Sem núcleo",
    "plot.no_generation" = "Nenhuma pessoa com geração preenchida.",
    "plot.no_ages" = "Ninguém vivo com ano de nascimento para calcular idades.",
    "plot.hover_gen" = "<b>%{x} geração</b>",
    "plot.axis_gen" = "Geração",
    "plot.axis_people" = "Pessoas",
    "plot.hover_people" = "<b>%{y}</b><br>%{x} pessoas<extra></extra>",
    "plot.gens.one" = "{n} geração",
    "plot.gens.other" = "{n} gerações",
    "plot.gen_only" = "só na {g}",
    "plot.gen_span" = "da {from} à {to}",
    "plot.whole_family" = "Família toda",
    "plot.axis_age" = "Idade (anos)",
    "plot.hover_age" = "<b>%{text}</b><br>%{x} anos<extra></extra>",
    "plot.min" = "mín. {n}",
    "plot.max" = "máx. {n}",
    "tree.nucleus_hover" = "Núcleo: {nucleus}",
    "tree.family" = "Família",
    "tree.not_recorded" = "Sem registro",
    "tree.ph_anon" = "<i>Pessoa ainda não registrada</i>",
    "tree.ph_named" = "<i>ainda sem ficha na planilha</i>",
    "focused.not_found" = "Pessoa não encontrada",
    "role.partner" = "Cônjuge",
    "role.partner_former" = "Cônjuge (anterior)",
    "role.mother" = "Mãe",
    "role.father" = "Pai",
    "role.son" = "Filho",
    "role.daughter" = "Filha",
    "role.child" = "Filho/a",
    "dates.present" = "Presente",

    "card.born" = "Nascimento: {date}",
    "card.died" = "Falecimento: {date}",
    "card.nucleus_gen" = "{nucleus} - geração {gen}",
    "card.mother" = "Mãe:",
    "card.father" = "Pai:",
    "card.partner" = "Cônjuge:",
    "card.children" = "Filhos:",
    "card.open_title" = "Ver a árvore desta pessoa",
    "card.cta" = "Ver árvore desta pessoa",
    "card.not_recorded_f" = "não registrada",
    "card.not_recorded_m" = "não registrado",
    "card.not_recorded_x" = "não registrado(a)",
    "card.no_row" = "{name} (sem ficha)",

    "bday.title" = "Aniversariantes",
    "bday.today" = "hoje",
    "bday.open" = "Ver o cartão desta pessoa",
    "bday.gen" = "{g} geração",
    "bday.spouse_of" = "cônjuge de {name}",
    "bday.turning" = " · {n} anos",
    "bday.remove_aria" = "Remover cartão de aniversariantes",
    "bday.remove" = "Remover",
    "bday.prev" = "Mês anterior",
    "bday.next" = "Próximo mês",
    "bday.back" = "Voltar para o mês atual",
    "bday.month_year" = "{month} de {year}",
    "bday.none" = "Ninguém da família faz aniversário em {month}.",

    "kin.choose_two" = "Escolha duas pessoas para ver o grau de parentesco entre elas.",
    "kin.same" = "As duas caixas estão com a mesma pessoa. Escolha outra para comparar.",
    "kin.none" = "Não há parentesco registrado na planilha entre {a} e {b}.",
    "kin.sentence" = "{a} é {term} de {b}{side}.",
    "kin.side.mother" = ", por parte de mãe",
    "kin.side.father" = ", por parte de pai",
    "kin.no_record" = "sem registro",
    "kin.and" = "e",
    "kin.common" = "Ancestrais em comum: ",
    "kin.civil" = "Pelo Código Civil: ",
    "kin.degree" = "parentesco {degree}",
    "kin.affinity" = "Parentesco por casamento: não há ancestral em comum.",
    "kin.path" = "Caminho na árvore",
    "kin.edge.up" = "pai/mãe de quem vem antes",
    "kin.edge.down" = "filho(a) de quem vem antes",
    "kin.edge.spouse" = "cônjuge de quem vem antes",

    "welcome.format" = "Formato do CSV e das fotos",
    "welcome.view" = "Ver árvore",
    "welcome.csv_label" = "1. Escolha o CSV da família",
    "welcome.browse" = "Procurar...",
    "welcome.no_file" = "Nenhum arquivo selecionado",
    "welcome.photos_label" = "2. Fotos (opcional): escolha a pasta",
    "welcome.choose_folder" = "Escolher pasta...",
    "welcome.no_folder" = "Nenhuma pasta selecionada",
    "welcome.photos_hint" = paste0(
      "Os nomes dos arquivos devem bater com a coluna <code>image_file</code> ",
      "do CSV. As fotos ficam só nesta sessão."
    ),
    "welcome.or" = "ou",
    "welcome.example" = "Usar CSV exemplo",

    "help.title" = "Como montar a sua árvore",
    "help.back" = "Voltar",
    "help.intro" = paste0(
      "O app monta a árvore a partir de um arquivo <strong>CSV</strong> com ",
      "uma linha por pessoa. As fotos são <strong>opcionais</strong>: sem ",
      "elas cada pessoa aparece com a inicial do nome."
    ),
    "help.sec_csv" = "1. O CSV",
    "help.csv_intro" = "Separado por vírgula, codificado em UTF-8 (para os acentos), com estes nomes de coluna na primeira linha:",
    "help.required" = "obrigatória",
    "help.optional" = "opcional",
    "help.col.name" = "Nome completo. É a chave: precisa ser único e é por ele que mãe, pai e cônjuge são ligados.",
    "help.col.sex" = "<code>M</code> ou <code>F</code>.",
    "help.col.generation" = paste0(
      "Número inteiro: 1 para a geração mais antiga, 2 para os filhos dela, e ",
      "assim por diante. Vazio: é calculada pela árvore — filho fica uma ",
      "geração abaixo da mãe e do pai, e cônjuges ficam na mesma geração."
    ),
    "help.col.nucleus" = "Nome do ramo da família. Define a cor da pessoa no desenho.",
    "help.col.birth_date" = paste0(
      "Data de nascimento, completa (<code>DD/MM/AAAA</code>) ou só o ano ",
      "(<code>AAAA</code>). Com a data completa, a pessoa aparece nos ",
      "aniversários do mês."
    ),
    "help.col.short_name" = "Como o nome aparece dentro da bola. Vazio: usa o primeiro nome.",
    "help.col.death_date" = paste0(
      "Data de falecimento, também em <code>DD/MM/AAAA</code> ou ",
      "<code>AAAA</code>. Vazio: a pessoa é considerada viva."
    ),
    "help.col.mother_name" = "Nome completo da mãe, exatamente como escrito na coluna name dela.",
    "help.col.father_name" = "Nome completo do pai, idem.",
    "help.col.partner_name" = "Nome completo do cônjuge, idem.",
    "help.col.image_file" = "Nome do arquivo da foto, com extensão (<code>maria.jpg</code>). Veja o item 2.",
    "help.csv_notes" = paste0(
      "Células vazias podem ficar em branco ou como <code>NA</code>. Mãe, pai ",
      "ou cônjuge citados que ainda não têm linha própria não são problema: o ",
      "app cria a ficha que falta para o ramo não ficar solto. Se dois irmãos ",
      "têm a mesma mãe desconhecida — diferente da mãe de um terceiro — ",
      "escreva <code>placeholder_1</code> nos dois e <code>placeholder_2</code> ",
      "no outro."
    ),
    "help.sec_example" = "Exemplo",
    "help.sec_photos" = "2. As fotos (se você quiser)",
    "help.photos_1" = "Formatos: <strong>JPG</strong> ou <strong>PNG</strong>.",
    "help.photos_2" = paste0(
      "O nome de cada arquivo tem que bater com o que está na coluna ",
      "<code>image_file</code> do CSV (maiúsculas e minúsculas não importam). ",
      "Quem não tiver foto correspondente aparece com a inicial do nome."
    ),
    "help.photos_3" = "Você escolhe a <strong>pasta inteira</strong> de uma vez, não arquivo por arquivo.",
    "help.photos_4" = "Cada foto é recortada em círculo automaticamente. Imagens quadradas, com o rosto no centro, ficam melhores.",
    "help.photos_5" = paste0(
      "<strong>As fotos ficam só nesta sessão:</strong> são guardadas numa ",
      "pasta temporária, nunca publicadas, e apagadas quando você fecha o app."
    ),
    "help.sec_nav" = "3. Navegando",
    "help.nav_1" = "Clique numa pessoa da árvore (ou busque pelo nome) para abrir o cartão dela na barra lateral.",
    "help.nav_2" = "Clique no cartão para ver a árvore só daquela pessoa, com pais, cônjuge e filhos."
  )
)

# Nomes dos meses fixos: format(x, "%B") depende do LC_TIME da máquina.
MONTHS <- list(
  en = c(
    "January", "February", "March", "April", "May", "June",
    "July", "August", "September", "October", "November", "December"
  ),
  pt = c(
    "janeiro", "fevereiro", "março", "abril", "maio", "junho",
    "julho", "agosto", "setembro", "outubro", "novembro", "dezembro"
  )
)

valid_lang <- function(lang) {
  if (length(lang) == 1 && !is.na(lang) && lang %in% LANGS) lang else "en"
}

i18n_lookup <- function(key, lang) {
  s <- I18N[[valid_lang(lang)]][[key]]
  if (is.null(s)) s <- I18N$en[[key]]
  if (is.null(s)) stop("i18n: missing key '", key, "'")
  s
}

# Texto de `key` no idioma, com `{nome}` trocado pelos argumentos. Vetorizado:
# argumentos com vários valores devolvem um texto por valor.
# Os parâmetros começam com ponto: o R casaria um `{k}` passado como `k = ...`
# com `key` por correspondência parcial.
tr <- function(.key, .lang = "pt", ...) {
  s <- i18n_lookup(.key, .lang)
  args <- list(...)
  if (length(args) == 0) {
    return(s)
  }
  n <- max(lengths(args))
  if (n == 0) {
    return(character(0))
  }
  out <- rep(s, n)
  for (nm in names(args)) {
    v <- rep_len(as.character(args[[nm]]), n)
    out <- vapply(
      seq_len(n),
      function(i) gsub(paste0("{", nm, "}"), v[i], out[i], fixed = TRUE),
      character(1)
    )
  }
  out
}

# Plural: usa `key.one` quando n == 1 e `key.other` nos demais casos.
tr_n <- function(.key, .n, .lang = "pt", ...) {
  vapply(
    seq_along(.n),
    function(i) {
      form <- if (!is.na(.n[i]) && .n[i] == 1) ".one" else ".other"
      tr(paste0(.key, form), .lang, n = .n[i], ...)
    },
    character(1)
  )
}

# Entradas que trazem HTML do próprio dicionário.
tr_html <- function(.key, .lang = "pt", ...) htmltools::HTML(tr(.key, .lang, ...))

# Como tr_html, mas os argumentos podem ser tags (nomes em negrito, o termo
# colorido...). Texto solto nos argumentos é escapado; o do dicionário não.
# Montar uma string evita o espaço que o htmltools põe entre filhos de uma tag.
tr_tags <- function(.key, .lang = "pt", ...) {
  args <- lapply(list(...), function(v) {
    if (inherits(v, c("shiny.tag", "shiny.tag.list", "html"))) {
      as.character(v)
    } else {
      htmltools::htmlEscape(as.character(v))
    }
  })
  htmltools::HTML(do.call(tr, c(list(.key, .lang), args)))
}

# "1st, 2nd, 3rd, 4th" / "1ª, 2ª" (geração é feminino em português).
ordinal <- function(n, lang = "pt") {
  if (valid_lang(lang) == "pt") {
    return(paste0(n, "ª"))
  }
  suffix <- c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]
  suffix[(n %% 100) %in% 11:13] <- "th"
  paste0(n, suffix)
}

# Só os textos que www/i18n.js troca no navegador (`data-i18n`).
i18n_static <- function(lang) {
  keys <- c(
    "app.title", "nav.tree", "nav.stats", "nav.kin", "nav.load", "nav.help",
    "search.label", "kin.person1", "kin.person2", "kin.placeholder", "kin.swap"
  )
  stats::setNames(lapply(keys, i18n_lookup, lang = lang), keys)
}

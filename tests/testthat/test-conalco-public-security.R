# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261116

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) PUBLIC PAYLOADS AND PRIVATE HISTORICAL PACKAGE BYTES
# <-----------------------------------------------------------------------------

test_that('public publication rejects archive paths and embedded credentials', {
  local_envvar(c(GITHUB_ACTIONS = NA_character_))
  local_dir(versioned_test_workspace())
  conalco_init_versioned('store', initial_empty = T)
  versioned_test_ingest('store', versioned_test_rows())
  output = tempfile('public_payload_')
  plan = conalco_prepare_publication('store', output, 'publish',
    'local_test', offline = T)
  expect_true(conalco_publication_security(output, plan$files$path))
  for (path in c('data/raw/archive.tar.gz', '.env',
      'data/conalco/versioned/commits/2030-01-01/extra.tar.gz'))
    expect_error(conalco_publication_security(output, path),
      'Unexpected public publication path')
  path = file.path(conalco_storage_config()$versioned_root,
    'commits/2030-01-01/observations.csv.gz')
  bytes = readBin(file.path(output, path), 'raw',
    file.size(file.path(output, path)))
  for (value in c(paste0('ghp_', strrep('A', 30)),
      paste0('sk-', strrep('c', 40)),
      paste0('session-', '=', strrep('b', 24)))) {
    connection = gzfile(file.path(output, path), 'wt')
    writeLines(value, connection)
    close(connection)
    expect_error(conalco_publication_security(output, path),
      'Sensitive content')
  }
  writeBin(bytes, file.path(output, path))
  expect_true(conalco_publication_security(output, plan$files$path))
})

test_that('historical package verification survives changed runtime code', {
  local_dir(versioned_test_workspace())
  conalco_init_versioned('store', initial_empty = T)
  versioned_test_ingest('store', versioned_test_rows())
  first = conalco_pack_increment('store', 'first', '2030-01-01')
  project = normalizePath('first/assembled')
  versioned_test_ingest('store', versioned_test_rows('2030-01-02'))
  write('# changed current runtime', 'R/storage_transport.R', append = T)
  expect_error(conalco_publish_increment('store', 'wrong',
    first$checkpoint, \(...) stop('Unexpected publication')),
    'Missing or damaged dependency')
  state = new.env(parent = emptyenv())
  state$writes = character()
  publish = \(source, path) {
    state$writes = c(state$writes, path)
    invisible(path)
  }
  second = conalco_publish_increment('store', 'second',
    first$checkpoint, publish, project = project)
  expect_identical(second$date, '2030-01-02')
  expect_true(endsWith(tail(state$writes, 1L),
    '/commits/2030-01-02.json'))
  write('damaged history', file.path(project, 'R/storage_transport.R'))
  expect_error(conalco_publish_increment('store', 'damaged',
    first$checkpoint, publish, project = project),
    'Missing or damaged dependency')
})

test_that('public commits reject other repositories before any Git command', {
  source(file.path(APM_ROOT, 'R', 'conalco_daily.R'), local = T)
  source(file.path(APM_ROOT, 'R', 'conalco_actions.R'), local = T)
  local_envvar(c(GITHUB_ACTIONS = 'true', GITHUB_REF = 'refs/heads/main',
    GITHUB_REPOSITORY_OWNER = 'senyzizou', GITHUB_REPOSITORY_ID = '123',
    APM_PRIVATE_REPOSITORY = 'false'))
  local_options(apm.conalco.storage = list(github_publication = 'versioned'))
  expect_error(actions_commit_publication(\(...) stop('Git must not run')),
    'canonical repository')
})

test_that('GitHub publication accepts either name with the canonical ID', {
  local_envvar(c(GITHUB_ACTIONS = 'true', GITHUB_REF = 'refs/heads/main',
    GITHUB_REPOSITORY_OWNER = 'senyzizou',
    GITHUB_REPOSITORY_ID = '1473329652'))
  for (repository in c('senyzizou/conalco-price-monitoring',
      'senyzizou/apm-source-01')) {
    for (event in c('schedule', 'workflow_dispatch')) {
      context = c(GITHUB_REPOSITORY = repository, GITHUB_EVENT_NAME = event)
      with_envvar(context, {
        expect_true(conalco_manual_gate('publish', event))
        expect_error(conalco_manual_gate('full', event), 'manual')
        expect_error(conalco_manual_gate('publish', 'local_test', offline = T),
          'manual')
        for (invalid in list(c(GITHUB_REPOSITORY_ID = '123'),
            c(GITHUB_REPOSITORY_ID = '1473329652x'),
            c(GITHUB_REPOSITORY_ID = NA_character_),
            c(GITHUB_REPOSITORY_OWNER = 'untrusted'),
            c(GITHUB_REF = 'refs/heads/other'),
            c(GITHUB_EVENT_NAME = 'push'))) {
          with_envvar(invalid,
            expect_error(conalco_manual_gate('publish', event), 'manual'))
        }
      })
    }
  }
  with_envvar(c(GITHUB_EVENT_NAME = 'push'),
    expect_error(conalco_manual_gate('publish', 'push'), 'manual'))
})

test_that('Conalco keeps its Berlin schedule', {
  workflow = readLines(file.path(APM_ROOT,
    '.github/workflows/conalco_daily.yml'))
  schedule = which(workflow == '  schedule:')
  expect_length(schedule, 1L)
  expect_identical(workflow[schedule + 1:4], c("    - cron: '0 9 * * *'",
    '      timezone: Europe/Berlin', "    - cron: '20 12 * * *'",
    '      timezone: Europe/Berlin'))
  expect_equal(sum(grepl('cron:', workflow, fixed = T)), 2L)
  expect_true(any(grepl("github.event.schedule == '20 12 * * *'",
    workflow, fixed = T)))
  expect_true(any(grepl("needs.catchup_admission.outputs.collect == 'true'",
    workflow, fixed = T)))
})

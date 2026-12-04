-- LSP, Linting, and Formatting plugins
local plugins = {
  {
    'williamboman/mason.nvim',
    build = ':MasonUpdate',
    config = function()
      require('mason').setup()
    end,
  },
  {
    'williamboman/mason-lspconfig.nvim',
    dependencies = { 'mason.nvim' },
    config = function()
      require('mason-lspconfig').setup({
        ensure_installed = {
          -- keep-sorted start
          'bashls',
          'jsonls',
          'marksman',
          'pyright',
          'yamlls',
          -- keep-sorted end
        },
      })
    end,
  },
  'neovim/nvim-lspconfig',
  {
    'hrsh7th/nvim-cmp',
    dependencies = {
      'hrsh7th/cmp-nvim-lsp',
      'hrsh7th/cmp-buffer',
      'hrsh7th/cmp-path',
    },
    config = function()
      local cmp = require('cmp')
      cmp.setup({
        enabled = false,
        mapping = cmp.mapping.preset.insert({
          ['<C-b>'] = cmp.mapping.scroll_docs(-4),
          ['<C-f>'] = cmp.mapping.scroll_docs(4),
          ['<C-e>'] = cmp.mapping.abort(),
          ['<CR>'] = cmp.mapping.confirm({ select = true }),
        }),
        sources = cmp.config.sources({
          { name = 'nvim_lsp' },
        }, {
          { name = 'buffer' },
          { name = 'path' },
        }),
      })
      vim.g.cmp_enabled = false
      vim.keymap.set('n', '<leader>da', function()
        vim.g.cmp_enabled = not vim.g.cmp_enabled
        cmp.setup({ enabled = vim.g.cmp_enabled })
        print('Auto-completion ' .. (vim.g.cmp_enabled and 'enabled' or 'disabled'))
      end, { desc = 'Toggle auto-completion' })
    end,
  },
  {
    'mfussenegger/nvim-lint',
    config = function()
      require('lint').linters_by_ft = {
        bash = { 'shellcheck' },
        json = { 'jsonlint' },
        python = { 'ruff' },
        sh = { 'shellcheck' },
        yaml = { 'yamllint' },
      }
      vim.api.nvim_create_autocmd({ 'BufWritePost', 'BufReadPost' }, {
        callback = function()
          local lint = require('lint')
          local linters = lint.linters_by_ft[vim.bo.filetype] or {}
          local available = {}
          for _, name in ipairs(linters) do
            local linter = lint.linters[name]
            local cmd = type(linter) == 'table' and (type(linter.cmd) == 'function' and linter.cmd() or linter.cmd) or name
            if vim.fn.executable(cmd) == 1 then
              table.insert(available, name)
            end
          end
          if #available > 0 then
            lint.try_lint(available)
          end
        end,
      })
    end,
  },
  {
    'stevearc/conform.nvim',
    opts = {
      formatters_by_ft = {
        bash = { 'shfmt' },
        json = { 'jq' },
        python = { 'black' },
        sh = { 'shfmt' },
        yaml = { 'yamlfmt' },
        zsh = { 'shfmt' },
      },
    },
    keys = {
      {
        '<leader>f',
        function() require('conform').format({ async = true, lsp_fallback = true }) end,
        desc = 'Format buffer',
      },
    },
  },
  {
    'stevearc/aerial.nvim',
    keys = {
      { '<leader>a', '<cmd>AerialToggle<CR>', desc = 'Toggle outline' },
      { '<leader>do', '<cmd>AerialToggle<CR>', desc = 'Toggle outline' },
    },
    config = function()
      require('aerial').setup({
        layout = { default_direction = 'right', width = 35 },
        filter_kind = false,
      })
      vim.keymap.set('n', '[a', '<cmd>AerialPrev<CR>', { desc = 'Previous symbol' })
      vim.keymap.set('n', ']a', '<cmd>AerialNext<CR>', { desc = 'Next symbol' })
    end,
  },
  {
    'folke/trouble.nvim',
    dependencies = { 'echasnovski/mini.icons' },
    keys = {
      { '<leader>xx', '<cmd>Trouble diagnostics toggle<CR>', desc = 'Diagnostics (Trouble)' },
      { '<leader>xd', '<cmd>Trouble diagnostics toggle filter.buf=0<CR>', desc = 'Buffer diagnostics (Trouble)' },
      { '<leader>xq', '<cmd>Trouble qflist toggle<CR>', desc = 'Quickfix (Trouble)' },
      { '<leader>xl', '<cmd>Trouble loclist toggle<CR>', desc = 'Location list (Trouble)' },
    },
    opts = {},
  },
}

-- LSP configuration function (called after lazy.setup)
local function setup()
  -- Store original diagnostic config for toggling
  local diagnostic_config = {
    virtual_text = { prefix = '●', spacing = 2 },
    signs = true,
    underline = true,
    update_in_insert = false,
  }
  vim.g.diagnostics_enabled = true

  -- Configure signature help display
  vim.lsp.handlers['textDocument/signatureHelp'] = function(err, result, ctx, config)
    config = config or {}
    config.border = 'rounded'
    return vim.lsp.handlers.signature_help(err, result, ctx, config)
  end

  -- Configure LSP servers (mason-lspconfig handles automatic setup)
  -- Get capabilities from nvim-cmp
  local cmp_ok, cmp_nvim_lsp = pcall(require, 'cmp_nvim_lsp')
  local capabilities = cmp_ok and cmp_nvim_lsp.default_capabilities() or {}

  -- Configure LSP diagnostics display
  vim.diagnostic.config({
    virtual_text = {
      prefix = '●',
      spacing = 2,
    },
    signs = true,
    underline = true,
    update_in_insert = false,
  })

  -- Set up LSP keymaps on attach
  -- jsonls hardcodes trailing commas in jsonc as warnings; no server setting
  -- overrides it (see jsonServer.js: trailingCommas = 'warning' for jsonc).
  -- Drop them client-side so other syntax errors still surface. jsonls serves
  -- diagnostics via the pull model, so filter both handler paths.
  local function drop_jsonc_trailing_comma(items, uri)
    local bufnr = vim.uri_to_bufnr(uri)
    if vim.bo[bufnr].filetype ~= 'jsonc' then
      return items
    end
    return vim.tbl_filter(function(d)
      return d.message ~= 'Trailing comma'
    end, items)
  end
  vim.lsp.config('jsonls', {
    handlers = {
      ['textDocument/publishDiagnostics'] = function(err, result, ctx, config)
        result.diagnostics = drop_jsonc_trailing_comma(result.diagnostics, result.uri)
        return vim.lsp.diagnostic.on_publish_diagnostics(err, result, ctx, config)
      end,
      ['textDocument/diagnostic'] = function(err, result, ctx, config)
        if result and result.items then
          result.items = drop_jsonc_trailing_comma(result.items, ctx.params.textDocument.uri)
        end
        return vim.lsp.diagnostic.on_diagnostic(err, result, ctx, config)
      end,
    },
  })

  vim.api.nvim_create_autocmd('LspAttach', {
    group = vim.api.nvim_create_augroup('UserLspConfig', { clear = true }),
    callback = function(ev)
      local buf = ev.buf
      vim.keymap.set('n', 'gd', vim.lsp.buf.definition, { buffer = buf, desc = 'Go to definition' })
      vim.keymap.set('n', 'gD', vim.lsp.buf.declaration, { buffer = buf, desc = 'Go to declaration' })
      vim.keymap.set('n', 'gr', vim.lsp.buf.references, { buffer = buf, desc = 'Go to references' })
      vim.keymap.set('n', 'gi', vim.lsp.buf.implementation, { buffer = buf, desc = 'Go to implementation' })
      vim.keymap.set('n', 'K', vim.lsp.buf.hover, { buffer = buf, desc = 'Hover documentation' })
      vim.keymap.set('n', '<C-k>', vim.lsp.buf.signature_help, { buffer = buf, desc = 'Signature help' })
      vim.keymap.set('i', '<C-k>', vim.lsp.buf.signature_help, { buffer = buf, desc = 'Signature help' })
      vim.keymap.set('n', '<leader>rn', vim.lsp.buf.rename, { buffer = buf, desc = 'Rename symbol' })
      vim.keymap.set('n', '<leader>ca', vim.lsp.buf.code_action, { buffer = buf, desc = 'Code action' })
      vim.keymap.set('n', '[d', vim.diagnostic.goto_prev, { buffer = buf, desc = 'Previous diagnostic' })
      vim.keymap.set('n', ']d', vim.diagnostic.goto_next, { buffer = buf, desc = 'Next diagnostic' })
      vim.keymap.set('n', '<leader>e', vim.diagnostic.open_float, { buffer = buf, desc = 'Show diagnostics' })
      vim.keymap.set('n', '<leader>dd', function()
        vim.g.diagnostics_enabled = not vim.g.diagnostics_enabled
        if vim.g.diagnostics_enabled then
          vim.diagnostic.config(diagnostic_config)
        else
          vim.diagnostic.config({
            virtual_text = false,
            signs = false,
            underline = false,
          })
        end
        print('Diagnostics ' .. (vim.g.diagnostics_enabled and 'enabled' or 'disabled'))
      end, { desc = 'Toggle diagnostics' })

      -- Auto-trigger signature help on ( and , (with small delay for LSP to catch up)
      vim.api.nvim_create_autocmd('InsertCharPre', {
        buffer = ev.buf,
        callback = function()
          if vim.v.char == '(' or vim.v.char == ',' then
            vim.defer_fn(function()
              -- Check if any attached LSP supports signature help
              local clients = vim.lsp.get_clients({ bufnr = ev.buf })
              for _, client in ipairs(clients) do
                if client:supports_method('textDocument/signatureHelp') then
                  vim.lsp.buf.signature_help()
                  return
                end
              end
            end, 50)
          end
        end,
      })
    end,
  })
end

return { plugins = plugins, setup = setup }

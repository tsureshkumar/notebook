-- ~/.config/nvim/lua/devtools.lua
-- AI / developer tooling plugins (tracked). Experimental local work goes in dev.lua (gitignored).
return {
    {
        -- VectorCode: repo-level RAG (code embeddings) for LLM plugins.
        -- CLI setup:  uv tool install vectorcode
        -- Per repo:   vectorcode init && vectorcode vectorise <files/globs>
        "Davidyz/VectorCode",
        version = "*", -- keep plugin pinned to releases to match the CLI
        build = "uv tool install --upgrade vectorcode",
        dependencies = { "nvim-lua/plenary.nvim" },
        cmd = { "VectorCode", "VectorCodeIndexNvim" },
        cond = function()
            return vim.fn.executable("vectorcode") == 1
        end,
        opts = function()
            return {
                n_query = 5,
                notify = true,
                timeout_ms = 5000,
                async_backend = "default", -- or "lsp" (needs `vectorcode-server`)
                async_opts = {
                    debounce = 10,
                    events = { "BufWritePost", "InsertEnter", "BufReadPost" },
                    exclude_this = true,
                    n_query = 5,
                    notify = false,
                    run_on_register = false,
                },
            }
        end,
        config = function(_, opts)
            require("vectorcode").setup(opts)

            local cfg = vim.uv.fs_realpath(vim.fn.stdpath("config")) or vim.fn.stdpath("config")

            vim.api.nvim_create_user_command("VectorCodeIndexNvim", function()
                local files = {}
                for _, pat in ipairs({ "init.lua", "lua/**/*.lua", "ftplugin/**/*.lua" }) do
                    vim.list_extend(files, vim.fn.globpath(cfg, pat, false, true))
                end

                local lazy_dir = vim.fn.stdpath("data") .. "/lazy"
                if vim.fn.isdirectory(lazy_dir) == 1 then
                    for _, pat in ipairs({ "*/doc/*.txt", "*/README.md" }) do
                        vim.list_extend(files, vim.fn.globpath(lazy_dir, pat, false, true))
                    end
                end

                if #files == 0 then
                    return vim.notify("VectorCode: no Neovim config/plugin files found", vim.log.levels.WARN)
                end

                vim.notify(("VectorCode: indexing %d Neovim config & plugin files..."):format(#files))

                local function run_vectorise()
                    local cmd = { "vectorcode", "vectorise", "--project_root", cfg }
                    vim.list_extend(cmd, files)
                    vim.system(cmd, { text = true }, function(r)
                        vim.schedule(function()
                            vim.notify(
                                "VectorCode Neovim index: " ..
                                (r.code == 0 and "done" or (r.stderr ~= "" and r.stderr or "failed")),
                                r.code == 0 and vim.log.levels.INFO or vim.log.levels.ERROR
                            )
                        end)
                    end)
                end

                if vim.fn.isdirectory(cfg .. "/.vectorcode") == 0 then
                    vim.system({ "vectorcode", "init" }, { cwd = cfg, text = true }, function(r)
                        if r.code ~= 0 then
                            return vim.schedule(function()
                                vim.notify("VectorCode init failed: " .. r.stderr, vim.log.levels.ERROR)
                            end)
                        end
                        run_vectorise()
                    end)
                else
                    run_vectorise()
                end
            end, { desc = "Index Neovim config and installed plugin docs into VectorCode" })

            vim.api.nvim_create_autocmd("BufWritePost", {
                pattern = { cfg .. "/*.lua", cfg .. "/**/*.lua" },
                callback = function(args)
                    if vim.fn.isdirectory(cfg .. "/.vectorcode") == 1 then
                        vim.system({ "vectorcode", "vectorise", "--project_root", cfg, args.file }, { text = true })
                    end
                end,
            })
        end,
        keys = {
            { "<leader>Vr", "<cmd>VectorCode register<cr>",   desc = "VectorCode: Register buffer" },
            { "<leader>Vd", "<cmd>VectorCode deregister<cr>", desc = "VectorCode: Deregister buffer" },
            { "<leader>Vn", "<cmd>VectorCodeIndexNvim<cr>",   desc = "VectorCode: Index Neovim config & plugins" },
            {
                "<leader>Vv",
                function()
                    vim.notify("VectorCode: vectorising " .. vim.fn.expand("%:t"))
                    vim.system({ "vectorcode", "vectorise", vim.fn.expand("%:p") }, { text = true }, function(r)
                        vim.schedule(function()
                            vim.notify("VectorCode vectorise: " .. (r.code == 0 and "done" or r.stderr),
                                r.code == 0 and vim.log.levels.INFO or vim.log.levels.ERROR)
                        end)
                    end)
                end,
                desc = "VectorCode: Vectorise current file",
            },
            {
                "<leader>Vq",
                function()
                    vim.ui.input({ prompt = "VectorCode query: " }, function(q)
                        if not q or q == "" then return end
                        local args = { "vectorcode", "query", "--pipe", "-n", "10" }
                        for w in q:gmatch("%S+") do table.insert(args, w) end
                        vim.system(args, { text = true }, function(r)
                            vim.schedule(function()
                                if r.code ~= 0 then
                                    return vim.notify(r.stderr, vim.log.levels.ERROR)
                                end
                                local ok, results = pcall(vim.json.decode, r.stdout)
                                local items = {}
                                for _, item in ipairs(ok and results or {}) do
                                    table.insert(items, { filename = item.path, lnum = 1, text = item.path })
                                end
                                vim.fn.setqflist({}, " ", { title = "VectorCode: " .. q, items = items })
                                vim.cmd("copen")
                            end)
                        end)
                    end)
                end,
                desc = "VectorCode: Query -> quickfix",
            },
        },
    },
    {
        "yetone/avante.nvim",
        enabled = false,
        -- if you want to build from source then do `make BUILD_FROM_SOURCE=true`
        -- ⚠️ must add this setting! ! !
        build = vim.fn.has("win32") ~= 0
            and "powershell -ExecutionPolicy Bypass -File Build.ps1 -BuildFromSource false"
            or "make",
        event = "VeryLazy",
        version = false, -- Never set this value to "*"! Never!
        init = function()
            -- Prevent Avante's strict 0.12 check from force-quitting Neovim on 0.11.x
            if vim.fn.has("nvim-0.11") == 1 and vim.fn.has("nvim-0.12") == 0 then
                local orig_has = vim.fn.has
                vim.fn.has = function(feature)
                    if feature == "nvim-0.12" then
                        local info = debug.getinfo(2, "S")
                        if info and info.source and info.source:find("avante", 1, true) then
                            return 1
                        end
                    end
                    return orig_has(feature)
                end
            end
        end,
        ---@module 'avante'
        ---@type avante.Config
        opts = {
            -- add any opts here
            -- this file can contain specific instructions for your project
            instructions_file = "avante.md",
            -- VectorCode RAG tool: lets the Avante agent semantically search the
            -- indexed repo (requires `vectorcode vectorise` to have been run).
            custom_tools = {
                {
                    name = "vectorcode_query",
                    description = "Semantic search over the current project's code using VectorCode. "
                        .. "Use it to find files relevant to a task before reading or editing them.",
                    param = {
                        type = "table",
                        fields = {
                            { name = "query", description = "Space-separated keywords / natural language query", type = "string" },
                            { name = "count", description = "Number of files to return (default 5)",             type = "integer", optional = true },
                        },
                    },
                    returns = {
                        { name = "result", description = "Relevant files with contents",      type = "string" },
                        { name = "error",  description = "Error message if the query failed", type = "string", optional = true },
                    },
                    func = function(params)
                        if vim.fn.executable("vectorcode") == 0 then
                            return nil, "vectorcode CLI not installed (uv tool install vectorcode)"
                        end
                        local cmd = { "vectorcode", "query", "--pipe", "-n", tostring(params.count or 5) }
                        for word in tostring(params.query or ""):gmatch("%S+") do
                            table.insert(cmd, word)
                        end
                        local res = vim.system(cmd, { text = true, cwd = vim.fn.getcwd() }):wait(30000)
                        if res.code ~= 0 then
                            return nil, (res.stderr ~= "" and res.stderr) or ("vectorcode exited " .. res.code)
                        end
                        return res.stdout, nil
                    end,
                },
            },
            -- for example
            provider = "ollama",
            providers = {
                gemini = {
                    -- Recommended models: "gemini-2.0-flash", "gemini-1.5-pro-latest"
                    -- See: https://ai.google.dev/gemini-api/docs/models/gemini
                    model = "gemini-2.5-flash",
                    timeout = 30000, -- milli seconds
                    extra_request_body = {
                        temperature = 0,
                        max_tokens = 20480,
                    },
                },
                ollama = {
                    endpoint = "http://127.0.0.1:11434",
                    model = "inkling-2-mini:26b-a5b-nvfp4",
                    is_env_set = function()
                        return require("avante.providers.ollama").check_endpoint_alive()
                    end,
                },
            },
        },
        dependencies = {
            "nvim-lua/plenary.nvim",
            "MunifTanjim/nui.nvim",
            { "ColinKennedy/mega.cmdparse", dependencies = { "ColinKennedy/mega.logging" } },
            --- The below dependencies are optional,
            "nvim-mini/mini.pick",           -- for file_selector provider mini.pick
            "nvim-telescope/telescope.nvim", -- for file_selector provider telescope
            "hrsh7th/nvim-cmp",              -- autocompletion for avante commands and mentions
            "ibhagwan/fzf-lua",              -- for file_selector provider fzf
            "folke/snacks.nvim",             -- for input provider snacks
            "nvim-tree/nvim-web-devicons",   -- or echasnovski/mini.icons
            {
                -- support for image pasting
                "HakonHarnes/img-clip.nvim",
                event = "VeryLazy",
                opts = {
                    -- recommended settings
                    default = {
                        embed_image_as_base64 = false,
                        prompt_for_file_name = false,
                        drag_and_drop = {
                            insert_mode = true,
                        },
                        -- required for Windows users
                        use_absolute_path = true,
                    },
                },
            },
            {
                -- Make sure to set this up properly if you have lazy=true
                'MeanderingProgrammer/render-markdown.nvim',
                opts = {
                    file_types = { "markdown", "Avante" },
                    html = { enabled = false },
                    latex = { enabled = false },
                    yaml = { enabled = false },
                },
                ft = { "markdown", "Avante" },
            },
        },
    },
    {
        "MeanderingProgrammer/render-markdown.nvim",
        opts = {
            file_types = { "markdown", "codecompanion" },
            html = { enabled = false },
            latex = { enabled = false },
            yaml = { enabled = false },
        },
        ft = { "markdown", "codecompanion" },
    },
    {
        "olimorris/codecompanion.nvim",
        dependencies = {
            "nvim-lua/plenary.nvim",
            "nvim-treesitter/nvim-treesitter",
            "Davidyz/VectorCode",
        },
        cmd = { "CodeCompanion", "CodeCompanionChat", "CodeCompanionActions", "CodeCompanionCmd" },
        keys = {
            { "<leader>ac", "<cmd>CodeCompanionChat Toggle<cr>", mode = { "n", "v" }, desc = "CodeCompanion: Toggle Chat" },
            { "<leader>aa", "<cmd>CodeCompanionActions<cr>",     mode = { "n", "v" }, desc = "CodeCompanion: Actions" },
            { "<leader>ai", ":CodeCompanion ",                   mode = { "n", "v" }, desc = "CodeCompanion: Inline Prompt" },
            {
                "<leader>ar",
                ":CodeCompanion Rephrase and improve the selected text, keeping the same meaning and tone.<cr>",
                mode = { "v" },
                desc = "CodeCompanion: Rephrase selection",
            },
        },
        opts = function()
            local cfg_dir = vim.uv.fs_realpath(vim.fn.stdpath("config")) or vim.fn.stdpath("config")
            local opts = {
                display = {
                    chat = {
                        -- Set show_reasoning = true (with fold_reasoning = true) to inspect model thinking
                        show_reasoning = false,
                        fold_reasoning = true,
                    },
                },
                strategies = {
                    chat = { adapter = "ollama" },
                    inline = { adapter = "ollama" },
                },
                adapters = {
                    ollama = function()
                        return require("codecompanion.adapters").extend("ollama", {
                            env = {
                                url = "http://127.0.0.1:8081", -- strata
                            },
                            schema = {
                                model = {
                                    default = "qwen4-35b-a3b-ud-q8_k_xl",
                                },
                            },
                        })
                    end,
                },
            }

            if vim.fn.executable("vectorcode") == 1 then
                opts.extensions = {
                    vectorcode = {
                        opts = {
                            prompt_library = {
                                ["Neovim Config & Plugins"] = {
                                    project_root = cfg_dir,
                                    file_patterns = { "init.lua", "lua/**/*.lua", "ftplugin/**/*.lua" },
                                },
                            },
                            tool_group = {
                                enabled = true,
                                extras = {},
                                collapse = false,
                            },
                            tool_opts = {
                                query = {
                                    max_num = { chunk = -1, document = -1 },
                                    default_num = { chunk = 50, document = 10 },
                                    include_stderr = false,
                                    use_lsp = false,
                                    no_duplicate = true,
                                    chunk_mode = false,
                                },
                            },
                        },
                    },
                }
            end

            return opts
        end,
    },
    {
        "folke/sidekick.nvim",
        event = "VeryLazy",
        opts = {},
        keys = {
            {
                "<leader>as",
                function()
                    require("sidekick.cli").toggle()
                end,
                mode = { "n", "v" },
                desc = "Sidekick: Toggle AI CLI",
            },
        },
    },
    {
        "nickjvandyke/opencode.nvim",
        dependencies = {
            "folke/snacks.nvim",
        },
        keys = {
            {
                "<leader>at",
                function()
                    require("opencode").toggle()
                end,
                mode = { "n", "t" },
                desc = "OpenCode: Toggle Terminal",
            },
            {
                "<leader>ao",
                function()
                    require("opencode").ask("@this: ")
                end,
                mode = { "n", "x" },
                desc = "OpenCode: Ask",
            },
            {
                "<leader>ax",
                function()
                    require("opencode").select()
                end,
                mode = { "n", "x" },
                desc = "OpenCode: Select",
            },
            {
                "go",
                function()
                    return require("opencode").operator("@this")
                end,
                mode = { "n", "x" },
                expr = true,
                desc = "OpenCode: Send range",
            },
            {
                "goo",
                function()
                    return require("opencode").operator("@this") .. "_"
                end,
                mode = { "n" },
                expr = true,
                desc = "OpenCode: Send line",
            },
        },
    },
}

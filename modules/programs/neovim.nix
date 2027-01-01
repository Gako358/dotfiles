_: {
  flake.homeModules.programs-neovim =
    { pkgs, ... }:
    {
      programs.neovim = {
        enable = true;
        viAlias = true;
        vimAlias = true;

        extraPackages = with pkgs; [
          ripgrep
          fd
        ];

        plugins = with pkgs.vimPlugins; [
          plenary-nvim
          telescope-fzf-native-nvim
          telescope-nvim
          nvim-web-devicons
          oil-nvim
          nvim-treesitter.withAllGrammars
        ];

        initLua = ''
          vim.g.mapleader = " "

          vim.o.number = true
          vim.o.ignorecase = true
          vim.o.smartcase = true
          vim.o.termguicolors = true

          local telescope = require("telescope.builtin")
          vim.keymap.set("n", "<leader>ff", telescope.find_files, { desc = "Find files" })
          vim.keymap.set("n", "<leader>fg", telescope.live_grep, { desc = "Live grep" })
          vim.keymap.set("n", "<leader>fb", telescope.buffers, { desc = "Buffers" })
          vim.keymap.set("n", "<leader>fr", telescope.oldfiles, { desc = "Recent files" })

          require("oil").setup()
          vim.keymap.set("n", "<leader>e", "<CMD>Oil<CR>", { desc = "Open Oil" })
          vim.keymap.set("n", "-", "<CMD>Oil<CR>", { desc = "Open parent directory" })

          require("telescope").load_extension("fzf")

          vim.api.nvim_create_autocmd("FileType", {
            callback = function(args)
              pcall(vim.treesitter.start, args.buf)
            end,
          })
        '';
      };
    };
}

# Linux

cd ~/Downloads
curl -fsSLO https://github.com/ryanoasis/nerd-fonts/releases/download/v3.5.1/FiraCode.zip
mkdir -p ~/.local/share/fonts/FiraCodeNerdFont
unzip FiraCode.zip -d ~/.local/share/fonts/FiraCodeNerdFont
fc-cache -fv

# macOS

brew install --cask font-fira-code-nerd-font

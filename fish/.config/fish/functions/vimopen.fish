function vimopen --description 'Opens all files of certain name fragment'
	set frag $argv[1]
    nvim $(find . -name "$frag")
end

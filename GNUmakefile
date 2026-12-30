############################################################# {{{1 ##########
#  Copyright © 2026 Maxim Reznik «reznikmm@gmail.com»
#			        Martin Krischik «krischik@users.sourceforge.net»
############################################################# }}}1 ##########

.PHONY: all development release validation pretty doc clean help

Project_Name := sdpcm

all: development development2

development release validation:
	alr --chdir=sdpcm			build	--$(@)
	alr --chdir=picowi			build	--$(@)
	alr --chdir=enet_bcm43362		build	--$(@)
	alr --chdir=enet_picowi			build	--$(@)
	alr --chdir=examples/blink		build	--$(@)
	alr --chdir=examples/emw3165_ping	build	--$(@)
	alr --chdir=examples/enet_ping		build	--$(@)

development2 release2 validation2:
	alr --chdir=pico2wi			build	--$(@:%2=%)
	alr --chdir=enet_pico2wi		build	--$(@:%2=%)
	alr --chdir=examples/pico2w_blink	build	--$(@:%2=%)
	alr --chdir=examples/pico2w_ping	build	--$(@:%2=%)

update clean:
	-alr index --update-all
	alr --chdir=sdpcm			$(@)
	alr --chdir=picowi			$(@)
	alr --chdir=pico2wi			$(@)
	alr --chdir=enet_bcm43362		$(@)
	alr --chdir=enet_picowi			$(@)
	alr --chdir=enet_pico2wi		$(@)
	alr --chdir=examples/blink		$(@)
	alr --chdir=examples/emw3165_ping	$(@)
	alr --chdir=examples/enet_ping		$(@)
	alr --chdir=examples/pico2w_blink	$(@)
	alr --chdir=examples/pico2w_ping	$(@)

vscode:
	"open" ${Project_Name}.code-workspace

edit_version:
	gvim */alire.toml examples/*/alire.toml

edit_make:
	gvim GNUmakefile

############################################################# {{{1 ##########
# vim: set nowrap tabstop=8 shiftwidth=4 softtabstop=8 noexpandtab :
# vim: set textwidth=0 filetype=make foldmethod=marker :
# vim: set spell spelllang=en_gb :

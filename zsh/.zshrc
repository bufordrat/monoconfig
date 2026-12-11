HOST=$(uname -n)
. ~/zshrc/general_zshrc
if [ -e ~/zshrc/"$HOST"_zshrc ] 
then . ~/zshrc/"$HOST"_zshrc
else :
fi

#
# Regular cron jobs for the temporal-networks package
#
0 4	* * *	root	[ -x /usr/bin/temporal-networks_maintenance ] && /usr/bin/temporal-networks_maintenance

import os.path

from odoo import models


class Tray(models.Model):
    _name = 'bakery.tray'

    def line(self):
        return os.getc
        #             ^cursor

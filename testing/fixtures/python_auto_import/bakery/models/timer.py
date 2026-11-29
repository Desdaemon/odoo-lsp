from odoo import models

#^import

class Timer(models.Model):
    _name = 'bakery.timer'

    def wait(self):
        return typing.TYPE_CH
        #                    ^cursor

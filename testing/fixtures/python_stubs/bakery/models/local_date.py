from odoo import models


class date:
    pass


class Cake(models.Model):
    _name = 'bakery.cake'

    def baked_on(self) -> date:
        return date()

    def test_local_class_wins(self):
        day = self.baked_on()
        #^type None

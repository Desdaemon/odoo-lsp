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

    def whisk(self):
        def whisk_once(times):
            return times

        whisk_once(1)
        #  ^def bakery/models/local_date.py:19:13
        #  ^hover (function) def whisk_once(times) -> ...

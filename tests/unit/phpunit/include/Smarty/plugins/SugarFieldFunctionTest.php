<?php

use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

require_once __DIR__ . '/../../../../../../include/Smarty/plugins/function.sugar_field.php';

class SugarFieldFunctionTest extends SuitePHPUnitFrameworkTestCase
{
    public function testFieldWithoutTabindexStaysInTheTabOrder(): void
    {
        self::assertStringNotContainsString('tabindex', $this->renderField([]));
    }

    public function testFieldKeepsTheGivenTabindex(): void
    {
        self::assertStringContainsString("tabindex='5'", $this->renderField(['tabindex' => 5]));
    }

    private function renderField(array $params): string
    {
        $smarty = new Sugar_Smarty();

        return smarty_function_sugar_field($params + [
            'parentFieldArray' => 'fields',
            'vardef' => ['name' => 'name', 'type' => 'varchar'],
            'displayType' => 'EditView',
            'displayParams' => [],
        ], $smarty);
    }
}

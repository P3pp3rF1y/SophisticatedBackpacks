package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.core.BlockPos;
import net.minecraft.core.HolderLookup;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.network.protocol.game.ClientboundBlockEntityDataPacket;
import net.minecraft.world.level.block.entity.BlockEntity;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.storage.ValueInput;
import net.minecraft.world.level.storage.ValueOutput;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import org.jspecify.annotations.Nullable;

import java.util.Optional;

public class SleepingBagBlockEntity extends BlockEntity {
	private Optional<SleepingBagDeployment> deployment = Optional.empty();
	private int color = SleepingUpgradeItem.DEFAULT_COLOR;
	private boolean pendingLoadCheck;

	public SleepingBagBlockEntity(BlockPos pos, BlockState state) {
		super(ModBlocks.SLEEPING_BAG_BLOCK_ENTITY.get(), pos, state);
	}

	public Optional<SleepingBagDeployment> getDeployment() {
		return deployment;
	}

	public int getColor() {
		return color;
	}

	@Override
	public void onLoad() {
		super.onLoad();
		if (level != null && !level.isClientSide()) {
			pendingLoadCheck = true;
			level.scheduleTick(worldPosition, ModBlocks.SLEEPING_BAG.get(), 1);
		}
	}

	boolean consumeLoadCheck() {
		boolean pending = pendingLoadCheck;
		pendingLoadCheck = false;
		return pending;
	}

	public void initialize(SleepingBagDeployment value, int fabricColor) {
		deployment = Optional.of(value);
		color = fabricColor;
		setChanged();
	}

	@Override
	protected void saveAdditional(ValueOutput output) {
		super.saveAdditional(output);
		deployment.ifPresent(value -> output.store("deployment", SleepingBagDeployment.CODEC, value));
		output.putInt("color", color);
	}

	@Override
	protected void loadAdditional(ValueInput input) {
		super.loadAdditional(input);
		deployment = input.read("deployment", SleepingBagDeployment.CODEC);
		color = input.getIntOr("color", SleepingUpgradeItem.DEFAULT_COLOR);
	}

	@Override
	public void preRemoveSideEffects(BlockPos pos, BlockState state) {
		super.preRemoveSideEffects(pos, state);
		if (level != null && !level.isClientSide()) {
			SleepingBagService.deploymentAt(level, pos).ifPresent(value -> SleepingBagService.removeDeployment(level, value, true));
		}
	}

	@Override
	public CompoundTag getUpdateTag(HolderLookup.Provider registries) {
		return saveWithoutMetadata(registries);
	}

	@Nullable
	@Override
	public ClientboundBlockEntityDataPacket getUpdatePacket() {
		return ClientboundBlockEntityDataPacket.create(this);
	}
}
